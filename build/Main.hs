module Main where

import Control.Concurrent    (forkIO, myThreadId, setNumCapabilities)
import Control.Exception     (IOException, try)
import Control.Monad         (void, when)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory      (createDirectoryIfMissing, doesFileExist)
import System.Environment    (getArgs)
import System.Exit           (die)
import System.FilePath       ((</>))
import EngineFiles           (bundlePlan, engineDir, modulePlan, readDingbats, readThemes,
                              discardStaleCache, recordCache, staleCache)
import Themes                (Themes (..), Theme (..), systemDark, themeLabel)
import EngineVersion         (compiledSourceHash, currentSourceHash)
import Config                (SiteConfig (..), readSiteConfig, configMake, identityFields, switchOn)
import SiteThreads           (siteThreads)
import Hakyll                (preprocess, storeDirectory, toFilePath)
import Hakyll.Core.Runtime   (RunMode (..))
import System.IO             (hPutStrLn, stderr)
import Hakyll.Main           (Command (..), Options (..), defaultParser, hakyllWithArgs)
import Golden                (renderFixture)
import Contract              (renderTemplate)
import Site                  (refusedPath, rules, siteConfigurationFor)
import Drafts                (currentUnpublished, scanUnpublished, unpublishedSummary,
                              withoutUnpublished)
import BibExtras             (BibExtra (..), parseBibExtras)
import ArchiveIndex          (normalizeUrl, trackingParams)
import Marks                 (epistemicVocabulary)
import PageScan              (pageLinks, publishedPages)
import DerivedImages         (recordVersion, refreshPairingStates, watchPairingStates)
import ItemDependencies      (dependenciesOnce, keptDependencies)
import qualified Data.Text    as T
import qualified Data.Text.IO as TIO
import Sections              (reservedSectionDirs, sectionOwnedTopLevelTags, directoryRouteSlugs)
import Contexts              (photoVariantWidths)
import qualified Data.Aeson  as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Set    as Set
import Data.List             (intercalate)
import Data.Maybe            (fromMaybe)
import Utils                 (boolSpellings, canonicalUrlPath, isDevBuild, outputDirFor, provedConfidenceWords,
                              stripHtmlComments, titleSlug)
import FooterData            (normaliseUrl, writeFooterData)
import Filters.Transclusion  (slugToUrl)
import RouteCheck            (siteRoutes, siteRulesValue, withCheckedRoutes)
import Tags                  (buildAllTags, pagedTags)
import Hakyll                (tagsMap)

-- | Stamp the start of this build into @data/build-stamp.txt@ before
-- Hakyll scans the provider directory. The file therefore always exists
-- and always differs from the previous run. The telemetry pages
-- (@/build/@, @/stats/@) @load@ it as a dependency so Hakyll recompiles
-- them on every build instead of serving a stale cached copy when no
-- tracked content changed. See build/Stats.hs and build/Site.hs.
writeBuildStamp :: IO ()
writeBuildStamp = do
    createDirectoryIfMissing True "data"
    t <- getPOSIXTime
    writeFile "data/build-stamp.txt" (show t ++ "\n")

-- | 'siteConfigurationFor' (not 'Hakyll.defaultConfiguration') is the
-- publication boundary: it extends Hakyll's @ignoreFile@ so that private
-- notes, key material, and editor/interpreter junk never become
-- identifiers, and therefore can never be routed into @_site/@. See
-- build/Site.hs. Pages flagged @draft: true@ are withheld after the rules
-- run instead ('withoutUnpublished', build/Drafts.hs): @ignoreFile@ sees
-- only bare file names, and a draft is known by its path.
--
-- Commands Hakyll does not see: @site config@ prints the typed site.yaml as
-- JSON; @site config --make@ prints an includable make fragment.
-- @site render-fixture <file.md>@ renders
-- a test fixture through the essay pipeline and writes nothing
-- (build/Golden.hs); @site render-template TEMPLATE CONTEXT WORKDIR@ prints
-- a template rendered with a fixture context, for the override contract's
-- hook check (build/Contract.hs), and @site identity-fields@ the identity
-- fields it is rendered with, a list's with its items' ('Config.identityFields');
-- @site footer-data@ splits the backlinks and
-- similar-links maps into per-page files between the two compile passes
-- (build/FooterData.hs); @site list-unpublished@ prints what a production
-- build withholds for @draft: true@; @site bib-extras FILE@ prints what the
-- .bib scanner (build/BibExtras.hs) reads from a file, one key per line;
-- @site shared-rules@ prints 'sharedRules' as JSON; @site private-paths@
-- echoes each path on stdin that the build refuses ('Site.refusedPath');
-- @site normalize-url@ prints each URL on stdin as the archive matches it
-- ('ArchiveIndex.normalizeUrl'), for tools/archive.py's parity test;
-- @site list-links ROOT@ prints each distinct link target on the published
-- pages under ROOT ("PageScan"), for tools/code-refs.py; @site list-routes@
-- prints every output path and the item routed there, tab-separated, for
-- tools/import-content.py (build/RouteCheck.hs); @site list-tags@ each tag
-- that gets a page, and @site expand-tags@ the pages the tags on stdin would
-- get ('Tags.pagedTags'), for tools/scaffold-photos.py; @site
-- strip-template-comments@ filters stdin as templates are ('Utils.stripHtmlComments'),
-- for its test, and @site system-dark@ as tokens.css and theme.css are
-- ('Themes.systemDark'); @site version@ the digest of the sources it was compiled
-- from ("EngineVersion"); @site css-bundles@ the stylesheet bundles it builds
-- and their files, by the site's switches (EngineFiles.cssBundles), and @site
-- script-modules@ the modules each script is served with (EngineFiles.scriptModules); @site
-- themes@ the site's themes, as its stylesheets declare them ("Themes"), and @site
-- dingbats@ its ornaments; @site list-dependencies@ each item and each
-- dependency the last build kept for it, tab-separated ("ItemDependencies").
-- A build refuses to run with other sources under engine/ than those
-- ('checkSources'), when two items share an output path, or when site.yaml
-- links a page of a switch it has off that nothing else builds
-- ('withCheckedRoutes').
main :: IO ()
main = do
    args <- getArgs
    case args of
        ["config"] -> readSiteConfig >>= LBS.putStrLn . Aeson.encode
        ["version"] -> putStrLn ("ozymandias sources " ++ compiledSourceHash)
        ["css-bundles"] -> readSiteConfig >>= LBS.putStrLn . Aeson.encode . Map.fromList . bundlePlan . switchOn
        ["script-modules"] -> readSiteConfig >>= LBS.putStrLn . Aeson.encode . Map.fromList . modulePlan . switchOn
        ["dingbats"] -> readDingbats >>= LBS.putStrLn . Aeson.encode
        ["themes"] -> readThemes >>= \t -> LBS.putStrLn $ Aeson.encode $ Map.fromList
            [ ("themes" :: String, Aeson.toJSON
                [ Map.fromList [ ("id" :: String, Aeson.toJSON (themeId x)), ("label", Aeson.toJSON (themeLabel (themeId x)))
                               , ("scheme", Aeson.toJSON (themeScheme x)), ("bg", Aeson.toJSON (themeBg x)) ]
                | x <- themeList t ])
            , ("light", Aeson.toJSON (themeLight t)), ("dark", Aeson.toJSON (themeDark t)) ]
        ["config", "--make"] -> readSiteConfig >>= putStr . configMake
        ["render-fixture", path] -> renderFixture path
        ["render-template", template, context, work] -> renderTemplate template context work
        ["identity-fields"] -> mapM_ (\(name, items, _) -> putStrLn (unwords (name : items))) identityFields
        ["list-unpublished"] -> scanUnpublished "content" >>= mapM_ putStrLn . unpublishedSummary
        ["shared-rules"] -> readSiteConfig >>= LBS.putStrLn . Aeson.encode . sharedRules
        ["private-paths"] -> getContents >>= mapM_ putStrLn . filter refusedPath . lines
        ["normalize-url"] -> TIO.getContents >>= mapM_ (TIO.putStrLn . normalizeUrl) . T.lines
        -- A title a line, its slug a line: tests/test_slugs.py holds the
        -- tools' rule to this one.
        ["slugify"] -> getContents >>= mapM_ (putStrLn . titleSlug) . lines
        -- A route or an address a line; its page's address, its footer
        -- key and where a transclusion of it points, tabs between:
        -- tests/test_page_address.py holds the three to one table.
        ["page-address"] -> getContents >>= mapM_ (\l -> putStrLn (intercalate "\t"
            [canonicalUrlPath l, normaliseUrl l, slugToUrl [] l])) . lines
        ["list-links", root] -> do
            cfg <- readSiteConfig
            urls <- concat <$> (publishedPages root >>= mapM (pageLinks cfg))
            mapM_ TIO.putStrLn (Set.toAscList (Set.fromList urls))
        ["bib-extras", path] -> do
            extras <- parseBibExtras path
            mapM_ (\(k, e) -> putStrLn (intercalate "\t"
                      [k, fromMaybe "" (bibFile e), intercalate "," (bibKeywords e)]))
                  (Map.toList extras)
        ["list-unpublished", root] -> scanUnpublished root >>= mapM_ putStrLn . unpublishedSummary
        ["list-routes"] -> do
            dev <- isDevBuild
            routed <- siteRoutes (siteConfigurationFor dev) (withoutUnpublished currentUnpublished rules)
            mapM_ (\(path, ident) -> putStrLn (path ++ "\t" ++ toFilePath ident)) routed
        ["list-dependencies"] -> do
            dev <- isDevBuild
            kept <- keptDependencies (storeDirectory (siteConfigurationFor dev))
            mapM_ putStrLn [ show item ++ "\t" ++ show d | (item, ds) <- kept, d <- ds ]
        ["expand-tags"] -> do
            cfg <- readSiteConfig
            -- No tag gets a page without the tag-pages switch.
            getContents >>= mapM_ putStrLn . (if switchOn cfg "tag-pages" then pagedTags cfg else const [])
                          . lines
        ["strip-template-comments"] -> interact stripHtmlComments
        ["system-dark"] -> readThemes >>= interact . systemDark . themeDark
        ["list-tags"] -> do
            dev <- isDevBuild
            cfg <- readSiteConfig
            tags <- siteRulesValue (siteConfigurationFor dev) (buildAllTags cfg)
            when (switchOn cfg "tag-pages") $ mapM_ (putStrLn . fst) (tagsMap tags)
        ["footer-data"] -> do
            dev <- isDevBuild
            when dev $ fail "footer-data: production builds only (a dev build's backlinks include drafts)"
            cfg <- readSiteConfig
            writeFooterData (switchOn cfg "similar-links") (switchOn cfg "tag-map") (outputDirFor False)
        _ -> do
            dev <- isDevBuild
            let conf = siteConfigurationFor dev
            -- Hakyll's own reading of the command line says which command
            -- this is: `site --verbose build` is a build too.
            options <- defaultParser conf
            let run = running (optCommand options)
            when (run /= NoBuild) checkSources
            -- A cache other engine sources wrote holds its items to that
            -- engine's dependencies: removed here, where make watch passes
            -- too, and the record written from the rules, after the clean a
            -- rebuild begins with ("EngineFiles"). A dry run compiles
            -- nothing, and changes neither: it says what the build will do.
            let store = storeDirectory conf
                dry   = case optCommand options of
                    Build RunModePrintOutOfDate -> True
                    _                           -> False
                recording = run /= NoBuild && not dry
            when (run /= NoBuild) $
                if dry
                    then do
                        stale <- staleCache compiledSourceHash store
                        when stale $ hPutStrLn stderr $
                            "site: " ++ store ++ " was written by other engine sources; the next build compiles everything"
                    else discardStaleCache compiledSourceHash store
            -- What the tools' records pair now, where the pages' dependencies
            -- look for it, before Hakyll reads the site. A dry run too: a
            -- state file is written only when what it says has changed, and
            -- then the pages built with the old one are out of date, which
            -- is what a dry run is asked.
            when (run /= NoBuild) refreshPairingStates
            -- And again as a watch runs: a pairing withdrawn while it does
            -- is no longer shown.
            when (run == Watching) (myThreadId >>= void . forkIO . watchPairingStates)
            siteThreads >>= setNumCapabilities
            -- Only a build that compiles: the stamp is new every time, and
            -- a dry run (or clean, check, server) that wrote it would call
            -- /build/ and /stats/ out of date and change the workspace
            -- (audit 2026-12-08, H06).
            when recording writeBuildStamp
            cfg <- readSiteConfig
            hakyllWithArgs conf options
                (when recording (preprocess (recordCache compiledSourceHash store))
                    >> withCheckedRoutes (siteSwitchedLinks cfg)
                        (dependenciesOnce (withoutUnpublished currentUnpublished rules)))

-- | What a Hakyll command does with the site's pages.
data Running = NoBuild | OneBuild | Watching deriving Eq

running :: Command -> Running
running command = case command of
    Build _  -> OneBuild
    Rebuild  -> OneBuild
    Check {} -> NoBuild
    Clean    -> NoBuild
    Deploy   -> NoBuild
    Server {} -> NoBuild
    _        -> Watching       -- watch, and the older name for it, preview

-- | Plan §3.7: a build runs with the engine sources this binary was compiled
--   from, so that its templates, scripts and tools are that engine's too.
--   The sources are compared, not the engine's commit: a commit that
--   changes no Haskell leaves the binary right for it. A tree with no
--   engine cabal file has no sources to compare: the tests' scratch sites,
--   which have only the engine's registry.
checkSources :: IO ()
checkSources = do
    present <- doesFileExist (engineDir </> "ozymandias.cabal")
    when present $ do
        found <- try (currentSourceHash engineDir) :: IO (Either IOException String)
        case found of
            Right here | here == compiledSourceHash -> pure ()
            Right _ -> die $ unlines
                [ "site: this generator was compiled from other sources than " ++ engineDir ++ "/ holds."
                , "      Rebuild it (cabal build exe:site), as make build does first. If cabal"
                , "      says it is up to date, check the project settings, freeze and module list in ozymandias.cabal." ]
            Left err -> die ("site: the engine's sources could not be read: " ++ show err)

-- | The lists the Python tools and tests must agree with the generator on,
--   read through @site shared-rules@ (tools/shared_rules.py) rather than
--   copied: each list is defined once, in its module, because copies drifted.
sharedRules :: SiteConfig -> Map.Map String Aeson.Value
sharedRules cfg = Map.fromList
    [ ("epistemic-vocabulary", Aeson.toJSON (Map.fromList epistemicVocabulary))
    , ("proved-confidence",    Aeson.toJSON provedConfidenceWords)
    , ("reserved-sections",    Aeson.toJSON (reservedSectionDirs cfg))
    , ("section-owned-tags",   Aeson.toJSON (sectionOwnedTopLevelTags cfg))
    , ("directory-slugs",      Aeson.toJSON (directoryRouteSlugs cfg))
    , ("photo-variant-widths", Aeson.toJSON photoVariantWidths)
    , ("derived-record-version", Aeson.toJSON recordVersion)
    , ("archive-tracking-params", Aeson.toJSON trackingParams)
    , ("boolean-spellings",    Aeson.toJSON (Map.fromList
          [ (name, [s | (s, b') <- boolSpellings, b' == b])
          | (name, b) <- [("true" :: String, True), ("false", False)] ]))
    ]
