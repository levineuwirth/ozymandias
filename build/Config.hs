{-# LANGUAGE OverloadedStrings #-}
-- | Site-owned identity and feeds, and the site's switches over the
-- engine's registry (engine/switches.yaml). Rule construction reads this
-- explicitly in 'preprocess'; compilers use 'loadConfig', so site.yaml and
-- the registry are real Hakyll dependencies. There is deliberately no
-- process-global configuration.
module Config
    ( SiteConfig (..), FeedSpec (..), FeedSection (..), ManifestConfig (..)
    , Section (..), writingDirs, sectionLandingTitle, Portal (..), tagDisplayName, NavLink (..), LibraryConfig (..)
    , Standalone (..), PageKind (..), Season (..), ReaderSetting (..), standaloneDir, engineSources, engineContentDirs
    , configRules, readSiteConfig, loadConfig, configField, switchOn, switchContext, bundleContext, registryPath
    , renderSiteFeed, configMake, photoFeed, sectionName, loadFeed
    , siteOwnHosts, identityContext, identityOver, identityFields, navigationContext, scriptContext, seasonContext, readerSettingContext
    , manifestRules
    , sourcePreviewPattern
    ) where

import Control.Monad (forM_, mfilter, unless, when)
import EngineFiles (assetsField, bundlePlan, engineDir, readDingbats, readThemes)
import Data.Aeson (FromJSON (..), ToJSON (..), Object,
                   withObject, withText, object, (.:), (.:?), (.!=), (.=), encode)
import Data.Aeson.Types (Parser)
import Themes (Themes (..), Theme (..), themeLabel)
import Data.Bifunctor (first)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Char (isControl, isSpace, toLower, toUpper)
import Data.List (find, intercalate, isPrefixOf, isSuffixOf, nub, sort, sortOn, stripPrefix)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Data.Yaml as Yaml
import Hakyll hiding (escapeHtml)
import System.FilePath (splitDirectories)
import Utils (escapeHtml, itemCredit)

data SiteConfig = SiteConfig
    { siteTitle :: String
    , siteAuthor :: String
    , siteAuthorSort :: String
    , siteEmail :: String
    , siteContactEmail :: String
    , siteUrl :: String
    , siteHost :: String
    , siteSourceRepo :: String
    , siteSourceBranch :: String
    , siteForgeHost :: String
    , siteContentLicense :: String
    , siteCodeLicense :: String
    , siteSigningFingerprint :: String
    , siteSigningTool :: String
    , siteManifest :: ManifestConfig
    , siteFeeds :: [FeedSpec]
    , siteSections :: [Section]
    , sitePortals :: [Portal]
      -- | Display names for tags that are not portals (site.yaml's
      --   @tag-names@), by tag path: @ai/llm: LLMs@. A tag with none is
      --   named by its last segment ('tagDisplayName').
    , siteTagNames :: Map.Map String String
      -- | The programming languages a work's own code may be written in
      --   (site.yaml's @languages@), by key: @rust: Rust@. A project in
      --   projects.yml, or an essay, names its languages by these keys, and
      --   a key not here fails the build, so one language has one name.
    , siteLanguages :: Map.Map String String
    , siteNavPrimary :: [NavLink]
      -- | The library page's settings: needed with the library switch on,
      --   and its see-also also lists the bibliography pages' links.
    , siteLibrary :: Maybe LibraryConfig
    , siteStandalone :: [Standalone]
    , siteFontPreloads :: [String]
      -- | Faces preloaded only on a page with maths (its @math@ flag): the
      --   math face, which has no size-matched fallback to stand in for it.
    , siteMathFontPreloads :: [String]
      -- | Where the site explains its epistemic profile (a path, with its
      --   anchor), which the footer's Epistemic heading links to; none, unlinked.
    , siteEpistemicAbout :: String
    , siteEpistemicAboutLabel :: String
      -- | What stands at the head of a page with an epistemic profile:
      --   @radar@ (the page's mark at the left, the profile's radar at the
      --   right), or the mark itself carrying the profile, as a @seal@ (its
      --   values lettered around it) or a @dial@ (a graduated ring, with a
      --   sentence beneath). Marks.standingField.
    , siteEpistemicFigure :: String
    , sitePopupProviders :: [String]
    , siteSeasons :: [Season]
    , siteReaderSettings :: [ReaderSetting]
      -- | The site's own scripts for every page (site.yaml's @scripts@):
      --   paths under @/js/@, published under the asset version as the
      --   engine's are, and loaded after them (but math.js, which comes
      --   last), deferred, before a page's own @js:@. A site's script extends the engine's registries
      --   (contract.yaml's scripts) from here rather than from each page.
    , siteScripts :: [String]
      -- | What @/source/@ publishes of the site's own files, as Hakyll globs
      --   over its paths (with the source-refs switch); inline code naming
      --   one, or a link to source-repo, previews it ("Filters.SourceRefs").
      --   Never the engine's: they are its repository's.
    , siteSourcePreview :: [String]
      -- | The engine's repository, which prose naming one of its files
      --   links to; none, and those stay unlinked.
    , siteEngineRepo :: String
    , siteSwitches :: Map.Map String Bool
      -- | The engine's static files (globs as served) of the switches the
      --   site has off, which it does not publish; set with the switches.
    , siteWithheld :: [String]
      -- | site.yaml's links (nav-primary, the library's see-also) to a page a
      --   switch the site has off publishes (its registry @routes@), each
      --   with that switch; set with the switches. The build refuses one
      --   that no other item builds ('RouteCheck.withCheckedRoutes'): a tag,
      --   a page collection or a standalone page may take the path.
    , siteSwitchedLinks :: [(String, String)]
    } deriving (Eq, Show)

-- | A seasonal dressing over one of the themes (site.yaml's @seasons@).
--   While its window is open, @from@ to @to@ inclusive (month-day; a window
--   whose @from@ is later than its @to@ runs through the new year), a
--   reader with no stored theme wears it and Settings offers it; once the
--   window closes, a reader who chose it gets @base@. @stylesheet@, screen
--   only, holds its tokens, scoped to @[data-season]@; @script@, if any, is
--   loaded only while the season is worn and registers decorations with
--   the stage (static/js/stage.js). theme.js and settings.js read them from
--   head.html's @ozy:season@ metas.
data Season = Season
    { seasonId :: String
    , seasonLabel :: String
    , seasonBase :: String
    , seasonFrom :: String
    , seasonTo :: String
    , seasonStylesheet :: String
    , seasonScript :: Maybe String
    } deriving (Eq, Show)

instance FromJSON Season where
    parseJSON = withObject "season" $ \o -> do
        onlyKeys ["id", "label", "base", "from", "to", "stylesheet", "script"] o
        s <- Season <$> o .: "id" <*> o .: "label" <*> o .: "base"
                    <*> o .: "from" <*> o .: "to" <*> o .: "stylesheet" <*> o .:? "script"
        unless (slug (seasonId s)) $
            fail ("season id must be lowercase letters, digits and hyphens: " ++ seasonId s)
        singleLine "season label" (seasonLabel s)
        forM_ [("from", seasonFrom s), ("to", seasonTo s)] $ \(key, day) ->
            unless (monthDay day) $
                fail ("season " ++ key ++ " must be a day of the year as MM-DD: " ++ day)
        unless (siteAsset ".css" (seasonStylesheet s) && "/css/" `isPrefixOf` seasonStylesheet s) $
            fail ("season stylesheet must be the site's .css path under /css/: " ++ seasonStylesheet s)
        forM_ (seasonScript s) $ \path -> unless (siteAsset ".js" path && "/js/" `isPrefixOf` path) $
            fail ("season script must be the site's .js path under /js/: " ++ path)
        pure s

instance ToJSON Season where
    toJSON s = object
        [ "id" .= seasonId s, "label" .= seasonLabel s, "base" .= seasonBase s
        , "from" .= seasonFrom s, "to" .= seasonTo s
        , "stylesheet" .= seasonStylesheet s, "script" .= seasonScript s ]

-- | A choice the site gives its readers in Settings (site.yaml's
--   @reader-settings@): a row labeled @label@ with a button for each of
--   @options@, named from its id as a theme is. The first option is the
--   default and is worn as nothing; another is worn as
--   @data-reader-ID="OPTION"@ on the root element and kept in the reader's
--   browser, so what each looks like is the site's stylesheets' to say.
--   theme.js and settings.js read them from head.html's @ozy:setting@ metas.
data ReaderSetting = ReaderSetting
    { readerId :: String
    , readerLabel :: String
    , readerOptions :: [String]
    } deriving (Eq, Show)

instance FromJSON ReaderSetting where
    parseJSON = withObject "reader setting" $ \o -> do
        onlyKeys ["id", "label", "options"] o
        r <- ReaderSetting <$> o .: "id" <*> o .: "label" <*> o .: "options"
        unless (slug (readerId r)) $
            fail ("reader setting id must be lowercase letters, digits and hyphens: " ++ readerId r)
        singleLine "reader setting label" (readerLabel r)
        forM_ (readerOptions r) $ \option -> unless (slug option) $
            fail ("reader setting option must be lowercase letters, digits and hyphens: " ++ option)
        when (length (readerOptions r) < 2) $
            fail ("reader setting needs two options or more: " ++ readerId r)
        when (nub (readerOptions r) /= readerOptions r) $
            fail ("reader setting options must be unique: " ++ readerId r)
        pure r

instance ToJSON ReaderSetting where
    toJSON r = object
        [ "id" .= readerId r, "label" .= readerLabel r, "options" .= readerOptions r ]

-- | MM-DD naming a day some year has (02-29 included).
monthDay :: String -> Bool
monthDay value = case value of
    [m1, m2, '-', d1, d2] | all (`elem` ['0'..'9']) [m1, m2, d1, d2] ->
        let month = read [m1, m2] :: Int
            day = read [d1, d2] :: Int
        in month >= 1 && month <= 12 && day >= 1
           && day <= [31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31] !! (month - 1)
    _ -> False

-- | A root-relative path to one of the site's files with the given
--   extension, safe to put in an attribute unescaped.
siteAsset :: String -> String -> Bool
siteAsset ext path = "/" `isPrefixOf` path && ext `isSuffixOf` path
    && safePath (drop 1 path)
    && all (\ch -> not (isSpace ch || isControl ch) && ch `notElem` ("\"'<>&" :: String)) path

data FeedSection = Essays | Blog | Fiction | Poetry | Music | Photos
    deriving (Eq, Show, Enum, Bounded)

sectionName :: FeedSection -> String
sectionName s = case s of
    Essays -> "essays"
    Blog -> "blog"
    Fiction -> "fiction"
    Poetry -> "poetry"
    Music -> "music"
    Photos -> "photography"

instance FromJSON FeedSection where
    parseJSON = withText "feed section" $ \s -> case s of
        "essays" -> pure Essays
        "blog" -> pure Blog
        "fiction" -> pure Fiction
        "poetry" -> pure Poetry
        "music" -> pure Music
        "photography" -> pure Photos
        _ -> fail ("unknown feed section: " ++ T.unpack s)

instance ToJSON FeedSection where
    toJSON = toJSON . sectionName

data FeedSpec = FeedSpec
    { feedPath :: FilePath
    , feedName :: String
    , feedSummary :: String
    , feedSections :: [FeedSection]
    , feedAdvertiseTitle :: String
    , feedAdvertise :: Bool
    , feedLimit :: Maybe Int
    } deriving (Eq, Show)

instance FromJSON FeedSpec where
    parseJSON = withObject "feed" $ \o -> do
        onlyKeys ["path", "title", "description", "sections", "advertise-title", "advertise", "limit"] o
        title <- o .: "title"
        f <- FeedSpec <$> o .: "path" <*> pure title <*> o .: "description"
                      <*> o .: "sections" <*> o .:? "advertise-title" .!= title
                      <*> o .:? "advertise" .!= True
                      <*> o .:? "limit"
        mapM_ (uncurry singleLine)
            [("feed path", feedPath f), ("feed title", feedName f),
             ("feed description", feedSummary f), ("feed advertise-title", feedAdvertiseTitle f)]
        unless (safePath (feedPath f) && ".xml" `isSuffixOf` feedPath f) $
            fail "feed path must be a relative .xml path without traversal"
        when (null (feedSections f) || nub (feedSections f) /= feedSections f) $
            fail "feed sections must be nonempty and unique"
        when (Photos `elem` feedSections f && not (photoFeed f)) $
            fail "photography feeds must contain only the photography section"
        when (maybe False (<= 0) (feedLimit f)) $
            fail "feed limit must be positive, or null for all entries"
        pure f

instance ToJSON FeedSpec where
    toJSON f = object
        [ "path" .= feedPath f, "title" .= feedName f
        , "description" .= feedSummary f, "sections" .= feedSections f
        , "advertise-title" .= feedAdvertiseTitle f
        , "advertise" .= feedAdvertise f, "limit" .= feedLimit f ]

-- | Identity in the web-app manifest. Icon routes and the application shell
-- live in its overridable template; text values are JSON-encoded at rendering.
data ManifestConfig = ManifestConfig
    { manifestName :: String
    , manifestShortName :: String
    , manifestDescription :: String
    , manifestThemeColor :: String
    , manifestBackgroundColor :: String
    } deriving (Eq, Show)

instance FromJSON ManifestConfig where
    parseJSON = withObject "manifest" $ \o -> do
        onlyKeys ["name", "short-name", "description", "theme-color", "background-color"] o
        m <- ManifestConfig <$> o .: "name" <*> o .: "short-name" <*> o .: "description"
                            <*> o .: "theme-color" <*> o .: "background-color"
        mapM_ (uncurry singleLine) (manifestValues m)
        pure m

manifestValues :: ManifestConfig -> [(String, String)]
manifestValues m = [("name", manifestName m), ("short-name", manifestShortName m),
                    ("description", manifestDescription m), ("theme-color", manifestThemeColor m),
                    ("background-color", manifestBackgroundColor m)]

instance ToJSON ManifestConfig where
    toJSON m = object [Key.fromString k .= v | (k, v) <- manifestValues m]

-- | A content section the site has: one of the engine's, by the directory
--   its pages are written in (@content/<dir>/…@), served at its address
--   (@/<address>/…@, the directory's name unless the site gives another),
--   with a landing at @<address>/index.html@ under its title. Its kind
--   labels its pages (@$item-kind$@); its dingbat is their default
--   ornament. The reserved content directories, the tags that may not have
--   pages and the wikilink directory slugs derive from these, the portals
--   and the standalone pages ("Sections"). A section site.yaml does not
--   list is not the site's: nothing of it is routed, and its directory
--   must hold nothing ("Site").
data Section = Section
    { sectionDir     :: String        -- ^ its sources: @content/<dir>/…@
    , sectionAddress :: String        -- ^ its pages: @<address>/…@
    , sectionTitle   :: Maybe String  -- ^ its landing's title; 'Nothing' takes the engine's
    , sectionKind    :: String        -- ^ @$item-kind$@
    , sectionDingbat :: Maybe String  -- ^ default ornament; 'Nothing' takes the fallback
    } deriving (Eq, Show)

-- | The sections of writing, which a site lists as it has them and may
--   serve at an address of its own. The others (music, photography) are
--   their switches', and their addresses are the engine's: templates and
--   scripts name them.
writingDirs :: [String]
writingDirs = map sectionName [Essays, Blog, Poetry, Fiction]

-- | A section's landing's title: the site's, or the engine's for it. As a
--   page's own @title:@ is, it is the template's to escape
--   (@$plain(title)$@ in the head).
sectionLandingTitle :: Section -> String
sectionLandingTitle s = fromMaybe engine's (sectionTitle s)
  where
    engine's = case sectionDir s of
        "essays"  -> "Essays"
        "blog"    -> "Blog"
        "poetry"  -> "Poetry"
        "fiction" -> "Fiction"
        dir       -> dir

-- The current rules own these section namespaces. This is a routing contract,
-- not another set of display defaults: names come from the engine's section
-- enumeration, while labels and ornaments remain site-owned. A section a
-- switch owns (its registry @section@) is routed only with the switch on
-- ('switchedSections').
sectionRoutes :: [String]
sectionRoutes = [sectionName s | s <- [minBound .. maxBound]]

instance FromJSON Section where
    parseJSON = withObject "section" $ \o -> do
        onlyKeys ["dir", "address", "title", "kind", "dingbat"] o
        dir <- o .: "dir"
        s <- Section dir <$> o .:? "address" .!= dir <*> o .:? "title"
                         <*> o .: "kind" <*> o .:? "dingbat"
        unless (slug (sectionDir s)) $ fail "section dir must be a lowercase slug"
        unless (sectionDir s `elem` sectionRoutes) $
            fail ("unsupported section directory: " ++ sectionDir s)
        unless (slug (sectionAddress s)) $ fail "section address must be a lowercase slug"
        unless (sectionAddress s == sectionDir s || sectionDir s `elem` writingDirs) $
            fail ("the " ++ sectionDir s ++ " section's address is the engine's; only "
                  ++ intercalate ", " writingDirs ++ " take one of their own")
        mapM_ (singleLine "section title") (sectionTitle s)
        singleLine "section kind" (sectionKind s)
        pure s

-- An address or a title is written only where the site gave one, so that
-- a configuration without them reads back as it was written.
instance ToJSON Section where
    toJSON s = object ([ "dir" .= sectionDir s ]
                       ++ [ "address" .= sectionAddress s | sectionAddress s /= sectionDir s ]
                       ++ [ "title" .= title | Just title <- [sectionTitle s] ]
                       ++ [ "kind" .= sectionKind s, "dingbat" .= sectionDingbat s ])

-- | A home-page portal: a top-level tag whose page is @/<tag>/@, in
--   home-page order. The navigation lists them alphabetically.
--
--   @facet@ groups portals that classify the same way (a site's might be
--   @form@, @research@ and @subject@): a portal's page offers the others
--   of its facet, and the home page and the navigation may group by it.
--   Portals without one form a single group, as all portals did before.
data Portal = Portal
    { portalName  :: String
    , portalTag   :: String
    , portalFacet :: String
    } deriving (Eq, Show)

instance FromJSON Portal where
    parseJSON = withObject "portal" $ \o -> do
        onlyKeys ["name", "tag", "facet"] o
        p <- Portal <$> o .: "name" <*> o .: "tag" <*> o .:? "facet" .!= ""
        singleLine "portal name" (portalName p)
        unless (slug (portalTag p)) $ fail "portal tag must be a lowercase slug"
        unless (null (portalFacet p) || slug (portalFacet p)) $
            fail "portal facet must be a lowercase slug"
        pure p

instance ToJSON Portal where
    toJSON p = object (["name" .= portalName p, "tag" .= portalTag p]
                       ++ ["facet" .= portalFacet p | not (null (portalFacet p))])

-- | A tag's display name: a portal's own name, else site.yaml's
--   @tag-names@, else its last segment with hyphens as spaces and the
--   first letter capitalized (@tech/cryptography@ → "Cryptography").
tagDisplayName :: SiteConfig -> String -> String
tagDisplayName cfg t =
    case [ portalName p | p <- sitePortals cfg, portalTag p == t ] of
        (n : _) -> n
        []      -> Map.findWithDefault humanized t (siteTagNames cfg)
  where
    lastSeg   = reverse (takeWhile (/= '/') (reverse t))
    humanized = case map (\ch -> if ch == '-' then ' ' else ch) lastSeg of
        (c0 : cs) -> toUpper c0 : cs
        []        -> t

-- | A labelled link in the navigation or among the library's see-also
--   links: root-relative, or an absolute HTTP(S) URL.
data NavLink = NavLink
    { navLabel :: String
    , navHref  :: String
    } deriving (Eq, Show)

instance FromJSON NavLink where
    parseJSON = withObject "link" $ \o -> do
        onlyKeys ["label", "href"] o
        l <- NavLink <$> o .: "label" <*> o .: "href"
        singleLine "link label" (navLabel l)
        let href = navHref l
            rootRelative = "/" `isPrefixOf` href && not ("//" `isPrefixOf` href)
        unless ((rootRelative || absoluteUrl href) && not (any isSpace href)) $
            fail "link href must be root-relative or an absolute HTTP(S) URL"
        pure l

instance ToJSON NavLink where
    toJSON l = object ["label" .= navLabel l, "href" .= navHref l]

-- | The library page: shelf sizes (a shelf shows the cap, raised by its
--   sidecar's @featured:@ list up to the maximum), the page's description
--   and its see-also links.
--
--   @shelve-by@ is @portals@ (a shelf per portal, an item on its first
--   portal's, an item with none left off) or @sections@ (the @leading@
--   portals' shelves first, each taking every item filed under it, then a
--   shelf per section for the rest, with the other portals in a row above).
data LibraryConfig = LibraryConfig
    { libraryShelfCap     :: Int
    , libraryShelfMax     :: Int
    , libraryDescription  :: String
    , librarySeeAlso      :: [NavLink]
    , libraryShelveBy     :: String
    , libraryLeading      :: [String]
    } deriving (Eq, Show)

instance FromJSON LibraryConfig where
    parseJSON = withObject "library" $ \o -> do
        onlyKeys ["shelf-cap", "shelf-max", "description", "see-also", "shelve-by", "leading"] o
        l <- LibraryConfig <$> o .: "shelf-cap" <*> o .: "shelf-max"
                           <*> o .: "description" <*> o .: "see-also"
                           <*> o .:? "shelve-by" .!= "portals" <*> o .:? "leading" .!= []
        unless (1 <= libraryShelfCap l && libraryShelfCap l <= libraryShelfMax l) $
            fail "library shelf-cap must be at least 1 and at most shelf-max"
        unless (libraryShelveBy l `elem` ["portals", "sections"]) $
            fail "library shelve-by must be portals or sections"
        unless (null (libraryLeading l) || libraryShelveBy l == "sections") $
            fail "library leading takes shelve-by: sections"
        singleLine "library description" (libraryDescription l)
        pure l

instance ToJSON LibraryConfig where
    toJSON l = object ([ "shelf-cap" .= libraryShelfCap l, "shelf-max" .= libraryShelfMax l
                       , "description" .= libraryDescription l, "see-also" .= librarySeeAlso l ]
                       ++ [ "shelve-by" .= libraryShelveBy l | libraryShelveBy l /= "portals" ]
                       ++ [ "leading" .= libraryLeading l | not (null (libraryLeading l)) ])

-- | The engine context a standalone page is compiled with: its compiler and
--   the fields its template reads ("Site").
data PageKind = EssayPage | PlainPage | NowPage | VitaPage | ProjectsPage
    deriving (Eq, Show, Enum, Bounded)

pageKindName :: PageKind -> String
pageKindName k = case k of
    EssayPage    -> "essay"     -- the essay pipeline: TOC, citations, sidenotes, scores
    PlainPage    -> "page"
    NowPage      -> "now"       -- data/now.yaml
    VitaPage     -> "vita"      -- yaml-source/data
    ProjectsPage -> "projects"  -- yaml-source/data/projects.yml

instance FromJSON PageKind where
    parseJSON = withText "page context" $ \t ->
        case lookup (T.unpack t) [(pageKindName k, k) | k <- [minBound .. maxBound]] of
            Just k  -> pure k
            Nothing -> fail ("unknown page context " ++ T.unpack t ++ "; known: "
                             ++ unwords (map pageKindName [minBound .. maxBound]))

instance ToJSON PageKind where
    toJSON = toJSON . pageKindName

-- | A one-off page: its source, the route it takes, its template (under
--   @templates/@) and the engine context it is compiled with. @scores@
--   copies and tracks the score fragments beside a source in its own
--   directory (@content/<dir>/scores/*.svg@, served at @/scores/@);
--   @dingbat@ is its default ornament; each flag is a template boolean
--   (@$if(<flag>)$@).
data Standalone = Standalone
    { standaloneSource   :: FilePath
    , standaloneRoute    :: FilePath
    , standaloneTemplate :: FilePath
    , standaloneContext  :: PageKind
    , standaloneScores   :: Bool
    , standaloneDingbat  :: Maybe String
    , standaloneFlags    :: [String]
    } deriving (Eq, Show)

instance FromJSON Standalone where
    parseJSON = withObject "standalone page" $ \o -> do
        onlyKeys ["source", "route", "template", "context", "scores", "dingbat", "flags"] o
        p <- Standalone <$> o .: "source" <*> o .: "route" <*> o .: "template"
                        <*> o .: "context" <*> o .:? "scores" .!= False
                        <*> o .:? "dingbat" <*> o .:? "flags" .!= []
        let source = standaloneSource p
        unless (safePath source && ".md" `isSuffixOf` source && '*' `notElem` source
                && take 1 (splitDirectories source) == ["content"]
                && length (splitDirectories source) `elem` [2, 3]) $
            fail "standalone source must be content/<page>.md or content/<dir>/<page>.md"
        when (source `elem` engineSources) $
            fail ("standalone source is one of the engine's own pages: " ++ source)
        forM_ [("route", standaloneRoute p), ("template", standaloneTemplate p)] $ \(name, path) ->
            unless (safePath path && ".html" `isSuffixOf` path) $
                fail ("standalone " ++ name ++ " must be a relative .html path without traversal")
        when (standaloneScores p && isNothing (standaloneDir p)) $
            fail "standalone scores need a source in its own directory"
        unless (all slug (standaloneFlags p)) $ fail "standalone flags must be lowercase slugs"
        pure p

instance ToJSON Standalone where
    toJSON p = object
        [ "source" .= standaloneSource p, "route" .= standaloneRoute p
        , "template" .= standaloneTemplate p, "context" .= standaloneContext p
        , "scores" .= standaloneScores p, "dingbat" .= standaloneDingbat p
        , "flags" .= standaloneFlags p ]

-- | The directory a standalone page's source sits in under @content/@,
--   if it has one of its own: @me@ for @content/me/index.md@.
standaloneDir :: Standalone -> Maybe String
standaloneDir p = case splitDirectories (standaloneSource p) of
    ["content", dir, _] -> Just dir
    _                   -> Nothing

-- | Top-level pages the engine compiles with rules of its own: the home
--   page, the library's intro and the commonplace book.
engineSources :: [FilePath]
engineSources = ["content/index.md", "content/library.md", "content/commonplace.md"]

-- | Directories under @content/@ the engine reads for itself: the tag and
--   bibliography sidecars, drafts, and per-page scripts.
engineContentDirs :: [String]
engineContentDirs = ["bibliography-meta", "drafts", "scripts", "tag-meta"]

-- | Directories at the site's root that are the engine's or the build's
--   whatever the site lists, so never a section's address: the engine's
--   content directories ('engineContentDirs': a dev build serves drafts
--   at @/drafts/@, and @make build@ deletes that directory), what the
--   generator writes for itself (@/assets/@, @/authors/@, @/code-refs/@,
--   @/data/@, @/scores/@, @/source/@), the directories of the engine's
--   @static/@, the downloaded ones included, and Pagefind's index, written
--   after the generator has run. The pages a switch generates
--   (@/stats/@, @/archive/@) are reserved with the switch on
--   ('switchedSections'). @tests/test_section_addresses.py@ checks the
--   list against the routes of a build.
engineAddresses :: [String]
engineAddresses = sort $ engineContentDirs ++
    [ "assets", "authors", "code-refs", "data", "images", "leaflet", "licenses", "models"
    , "pagefind", "pdfjs", "scores", "source", "templates", "transformers", "vega" ]

instance FromJSON SiteConfig where
    parseJSON = withObject "site config" $ \o -> do
        onlyKeys (map Key.fromString identityKeys
                  ++ ["feeds", "manifest", "signing-fingerprint", "signing-tool", "sections", "portals", "tag-names", "languages",
                      "nav-primary", "library", "standalone", "font-preloads", "math-font-preloads", "epistemic-about",
                      "epistemic-about-label", "epistemic-figure", "popup-providers", "seasons", "reader-settings",
                      "scripts", "source-preview",
                      "engine-repo", "switches"]) o
        c <- SiteConfig <$> o .: "title" <*> o .: "author" <*> o .: "author-sort"
                        <*> o .: "email" <*> o .: "contact-email"
                        <*> o .: "url" <*> o .: "host"
                        <*> o .:? "source-repo" .!= "" <*> o .:? "source-branch" .!= "main"
                        <*> o .:? "forge-host" .!= "" <*> o .: "content-license"
                        <*> o .:? "code-license" .!= "" <*> o .:? "signing-fingerprint" .!= ""
                        <*> o .:? "signing-tool" .!= "gpg"
                        <*> o .: "manifest" <*> o .: "feeds"
                        <*> o .: "sections" <*> o .: "portals"
                        <*> o .:? "tag-names" .!= Map.empty
                        <*> o .:? "languages" .!= Map.empty
                        <*> o .: "nav-primary" <*> o .:? "library"
                        <*> o .: "standalone" <*> o .:? "font-preloads" .!= []
                        <*> o .:? "math-font-preloads" .!= []
                        <*> o .:? "epistemic-about" .!= ""
                        <*> o .:? "epistemic-about-label" .!= "About"
                        <*> o .:? "epistemic-figure" .!= "radar"
                        <*> o .:? "popup-providers" .!= []
                        <*> o .:? "seasons" .!= []
                        <*> o .:? "reader-settings" .!= []
                        <*> o .:? "scripts" .!= []
                        <*> o .:? "source-preview" .!= [] <*> o .:? "engine-repo" .!= ""
                        <*> o .:? "switches" .!= Map.empty <*> pure [] <*> pure []
        mapM_ (uncurry singleLine)
            [ (key, value) | (key, value) <- identityValues c, not (null value && key `elem` unstatedKeys) ]
        singleLine "epistemic-about-label" (siteEpistemicAboutLabel c)
        forM_ [("font-preloads", siteFontPreloads c), ("math-font-preloads", siteMathFontPreloads c)] $ \(key, hrefs) ->
            forM_ hrefs $ \href ->
                unless (siteAsset ".woff2" href) $
                    fail (key ++ " must be the site's .woff2 paths: " ++ href)
        let about = siteEpistemicAbout c
        unless (null about || ("/" `isPrefixOf` about
                               && all (\ch -> not (isSpace ch || isControl ch) && ch `notElem` ("\"'<>&" :: String)) about)) $
            fail ("epistemic-about must be a path on the site: " ++ about)
        unless (siteEpistemicFigure c `elem` ["radar", "seal", "dial"]) $
            fail ("epistemic-figure must be radar, seal or dial: " ++ siteEpistemicFigure c)
        let seasonIds = map seasonId (siteSeasons c)
        when (nub seasonIds /= seasonIds) $ fail "season ids must be unique"
        forM_ (siteScripts c) $ \path -> unless (siteAsset ".js" path && "/js/" `isPrefixOf` path) $
            fail ("scripts must be the site's .js paths under /js/: " ++ path)
        when (nub (siteScripts c) /= siteScripts c) $ fail "scripts must be unique"
        let readerIds = map readerId (siteReaderSettings c)
        when (nub readerIds /= readerIds) $ fail "reader setting ids must be unique"
        when (any isControl (siteSigningFingerprint c)) $
            fail "signing-fingerprint must be a single-line string"
        unless (siteSigningTool c `elem` ["gpg", "sq"]) $
            fail ("signing-tool must be gpg or sq: " ++ siteSigningTool c)
        mapM_ (\(name, value) -> unless (absoluteUrl value && not ("/" `isSuffixOf` value)) $
            fail (name ++ " must be an absolute HTTP(S) URL without a trailing slash"))
            ([("url", siteUrl c)]
             ++ [(name, value) | (name, value) <- [("source-repo", siteSourceRepo c), ("engine-repo", siteEngineRepo c)]
                               , not (null value)])
        forM_ (siteSourcePreview c) $ \glob ->
            unless (sourceGlob glob) $
                fail ("source-preview must be globs over the site's own paths: " ++ glob)
        mapM_ (\value -> unless (all (`elem` (['a'..'z'] ++ ['0'..'9'] ++ ".-")) value) $
            fail "host and forge-host must be lowercase hostnames") [siteHost c, siteForgeHost c]
        -- Links to the host, with or without www., are this site's own; a
        -- host that disagrees with url would mark the site's links external.
        when (null (bareHost c)) $ fail "host must name a domain, not just www."
        unless (urlHost (siteUrl c) `elem` siteOwnHosts c) $
            fail "url's hostname must be host, with or without a leading www."
        mapM_ (\value -> unless (all (`elem` (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "-._")) value) $
            fail "license identifiers must be safe file names") [siteContentLicense c, siteCodeLicense c]
        unless (safePath (siteSourceBranch c)) $ fail "source-branch must be a relative path without traversal"
        let paths = map feedPath (siteFeeds c)
        when (nub paths /= paths) $ fail "feed paths must be unique"
        let dirs = map sectionDir (siteSections c)
            tags = map portalTag (sitePortals c)
        when (nub dirs /= dirs) $ fail "section dirs must be unique"
        let addresses = map sectionAddress (siteSections c)
        when (nub addresses /= addresses) $ fail "section addresses must be unique"
        forM_ (siteSections c) $ \s ->
            when (sectionAddress s /= sectionDir s && sectionAddress s `elem` sectionRoutes) $
                fail ("section address is another section's directory: " ++ sectionAddress s)
        forM_ addresses $ \address -> when (address `elem` engineAddresses) $
            fail ("section address is a directory of the engine's: " ++ address)
        when (nub tags /= tags) $ fail "portal tags must be unique"
        forM_ (Map.toList (siteTagNames c)) $ \(t, name) -> do
            unless (all slug (splitDirectories t) && not (null t)) $
                fail ("tag-names keys must be tag paths of lowercase slugs: " ++ t)
            singleLine "tag name" name
        forM_ (Map.toList (siteLanguages c)) $ \(k, name) -> do
            unless (slug k) $ fail ("languages keys must be lowercase slugs: " ++ k)
            singleLine "language name" name
        let sources = map standaloneSource (siteStandalone c)
            routes  = map standaloneRoute (siteStandalone c)
        when (nub sources /= sources || nub routes /= routes) $
            fail "standalone sources and routes must be unique"
        forM_ (siteStandalone c) $ \p -> forM_ (standaloneDir p) $ \dir ->
            when (dir `elem` dirs ++ engineContentDirs) $
                fail ("standalone source is inside a section or engine directory: " ++ standaloneSource p)
        pure c

instance ToJSON SiteConfig where
    toJSON c = object ([Key.fromString k .= v | (k, v) <- identityValues c]
                       ++ [ "tag-names" .= siteTagNames c | not (Map.null (siteTagNames c)) ]
                       ++ [ "languages" .= siteLanguages c | not (Map.null (siteLanguages c)) ]
                       ++ ["feeds" .= siteFeeds c, "manifest" .= siteManifest c,
                           "signing-fingerprint" .= siteSigningFingerprint c,
                           "signing-tool" .= siteSigningTool c,
                           "sections" .= siteSections c, "portals" .= sitePortals c,
                           "nav-primary" .= siteNavPrimary c, "library" .= siteLibrary c,
                           "standalone" .= siteStandalone c,
                           "font-preloads" .= siteFontPreloads c,
                           "math-font-preloads" .= siteMathFontPreloads c,
                           "epistemic-about" .= siteEpistemicAbout c,
                           "epistemic-about-label" .= siteEpistemicAboutLabel c,
                           "epistemic-figure" .= siteEpistemicFigure c,
                           "popup-providers" .= sitePopupProviders c,
                           "seasons" .= siteSeasons c,
                           "reader-settings" .= siteReaderSettings c,
                           "scripts" .= siteScripts c,
                           "source-preview" .= siteSourcePreview c,
                           "engine-repo" .= siteEngineRepo c,
                           "switches" .= siteSwitches c])

identityKeys :: [String]
identityKeys = ["title", "author", "author-sort", "email", "contact-email", "url", "host",
                "source-repo", "source-branch", "forge-host", "content-license", "code-license"]

-- | What a site may leave out, or give empty, each with an effect of its
--   own (README, "site.yaml"): without source-repo nothing links a
--   repository ('statedField') and the source-refs switch is refused;
--   without forge-host no link is marked a forge's ("Filters.Links");
--   without code-license none is named and no LICENSE goes to /licenses/
--   ("Site"). A site whose source is not public leaves out all three.
unstatedKeys :: [String]
unstatedKeys = ["source-repo", "forge-host", "code-license"]

identityValues :: SiteConfig -> [(String, String)]
identityValues c = zip identityKeys
    [siteTitle c, siteAuthor c, siteAuthorSort c, siteEmail c, siteContactEmail c,
     siteUrl c, siteHost c, siteSourceRepo c, siteSourceBranch c, siteForgeHost c,
     siteContentLicense c, siteCodeLicense c]

onlyKeys :: [Key.Key] -> Object -> Parser ()
onlyKeys allowed o = unless (null unknown) $
    fail ("unknown configuration keys: " ++ intercalate ", " (map Key.toString unknown))
  where unknown = filter (`notElem` allowed) (KM.keys o)

singleLine :: String -> String -> Parser ()
singleLine name value = when (null value || any isControl value) $
    fail (name ++ " must be a nonempty single-line string")

-- | The publication and link filters share this boundary. A wildcard in
--   the first component can match engine/ even when the configuration
--   never names that directory literally. An empty list matches nothing.
sourcePreviewPattern :: SiteConfig -> Pattern
sourcePreviewPattern cfg =
    foldr (.||.) (fromList []) (map fromGlob (siteSourcePreview cfg))
        .&&. complement (fromGlob (engineDir ++ "/**"))

-- | A glob over a site path: relative, without traversal or a stray
--   character, and not under @engine/@, whose files the site never publishes.
sourceGlob :: String -> Bool
sourceGlob glob = safePath glob && all globChar glob
    && take 1 (splitDirectories glob) /= [engineDir]
  where
    globChar ch = ch `elem` (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "/._-+*")

safePath :: FilePath -> Bool
safePath path = not (null path) && not ("/" `isPrefixOf` path)
    && all (`notElem` [".", "..", ""]) (splitDirectories path)
    && not (any (`elem` ("\\?#:" :: String)) path)

-- | A lowercase name for a URL path segment or a content directory.
slug :: String -> Bool
slug value = case value of
    c : _ -> c /= '-' && all (`elem` (['a'..'z'] ++ ['0'..'9'] ++ "-")) value
    []    -> False

absoluteUrl :: String -> Bool
absoluteUrl value = any (`isPrefixOf` value) ["https://", "http://"]
    && not (any (`elem` (" \t\r\n" :: String)) value)

-- | The lowercased hostname of an absolute HTTP(S) URL, without its
--   scheme, userinfo, port and path.
urlHost :: String -> String
urlHost url = map toLower (takeWhile (/= ':') (afterUserinfo authority))
  where
    authority = takeWhile (/= '/') (drop 3 (dropWhile (/= ':') url))
    afterUserinfo a = case break (== '@') a of
        (_, '@' : rest) -> rest
        _ -> a

-- | The hostnames that are this site's own: the configured host with and
--   without a leading @www.@, whichever of the two site.yaml names. Link
--   classification and the url check share this one definition.
siteOwnHosts :: SiteConfig -> [String]
siteOwnHosts c = [bareHost c, "www." ++ bareHost c]

bareHost :: SiteConfig -> String
bareHost c = fromMaybe (siteHost c) (stripPrefix "www." (siteHost c))

photoFeed :: FeedSpec -> Bool
photoFeed f = feedSections f == [Photos]

-- | The registry, then site.yaml: the site's config with its switches
--   resolved ('resolveSwitches').
decodeConfig :: BS.ByteString -> BS.ByteString -> Either String SiteConfig
decodeConfig registryBytes siteBytes = do
    registry <- decode registryPath registryBytes
    cfg      <- decode "site.yaml" siteBytes
    resolved <- first ("site.yaml: " ++) (resolveSwitches registry (siteSwitches cfg))
    first ("site.yaml: " ++) (switchedSections registry resolved cfg)
    first ("site.yaml: " ++) (switchedContexts registry resolved cfg)
    let providers = maybe [] switchProviders (Map.lookup "popups" registry)
        noProvider = filter (`notElem` providers) (sitePopupProviders cfg)
    unless (null noProvider) $
        Left ("site.yaml: popup-providers: popups.js has no " ++ intercalate ", " noProvider)
    let withheld = [ glob | (name, spec) <- Map.toList registry
                          , not (Map.findWithDefault False name resolved), glob <- switchAssets spec ]
    when (Map.findWithDefault False "signing" resolved && null (siteSigningFingerprint cfg)) $
        Left "site.yaml: the signing switch needs a signing-fingerprint"
    when (Map.findWithDefault False "source-refs" resolved && null (siteSourceRepo cfg)) $
        Left "site.yaml: the source-refs switch needs a source-repo"
    when (Map.findWithDefault False "library" resolved && isNothing (siteLibrary cfg)) $
        Left "site.yaml: the library switch needs a library block"
    let ornamented = [ sectionDir s | s <- siteSections cfg, isJust (sectionDingbat s) ]
                  ++ [ standaloneSource p | p <- siteStandalone cfg, isJust (standaloneDingbat p) ]
    unless (null ornamented || Map.findWithDefault False "dingbats" resolved) $
        Left ("site.yaml: a default ornament needs the dingbats switch: " ++ intercalate ", " ornamented)
    let scored = [ standaloneSource p | p <- siteStandalone cfg, standaloneScores p ]
    unless (null scored || Map.findWithDefault False "music" resolved) $
        Left ("site.yaml: standalone scores need the music switch: " ++ intercalate ", " scored)
    pure cfg { siteSwitches = resolved, siteWithheld = withheld
             , siteSwitchedLinks = switchedLinks registry resolved cfg }
  where
    decode :: FromJSON a => FilePath -> BS.ByteString -> Either String a
    decode path = first ((path ++ ": ") ++) . first Yaml.prettyPrintParseException . Yaml.decodeEither'

readSiteConfig :: IO SiteConfig
readSiteConfig = do
    registry <- BS.readFile registryPath
    site     <- BS.readFile "site.yaml"
    c        <- either fail pure (decodeConfig registry site)
    themes   <- map themeId . themeList <$> readThemes
    dingbats <- readDingbats
    either (fail . ("site.yaml: " ++)) (const (pure c))
        (seasonsDress themes c >> ornamentsKnown dingbats c)

-- | Each ornament site.yaml names (a section's or a standalone page's
--   default) is one the site's stylesheets draw ('EngineFiles.readDingbats').
--   A probe site whose stylesheets draw none has its names unchecked, as
--   one with no themes has its seasons.
ornamentsKnown :: [String] -> SiteConfig -> Either String ()
ornamentsKnown [] _ = Right ()
ornamentsKnown known c = forM_ named $ \(d, owner) -> unless (d `elem` known) $
    Left ("unknown dingbat " ++ d ++ " (" ++ owner ++ "); the stylesheets draw "
          ++ unwords known ++ ": a dingbat is a rule for body[data-dingbat=\"NAME\"] in them")
  where
    named = [ (d, sectionDir s) | s <- siteSections c, Just d <- [sectionDingbat s] ]
         ++ [ (d, standaloneSource p) | p <- siteStandalone c, Just d <- [standaloneDingbat p] ]

-- | Each season dresses one of the site's themes (its stylesheets',
--   "Themes"), and is named apart from them, as theme.js and settings.js
--   tell a stored season from a stored theme by name. A probe site with no
--   themes has its seasons unchecked.
seasonsDress :: [String] -> SiteConfig -> Either String ()
seasonsDress [] _ = Right ()
seasonsDress themes c = forM_ (siteSeasons c) $ \s -> do
    when (seasonId s `elem` themes) $ Left ("season id names a theme: " ++ seasonId s)
    unless (seasonBase s `elem` themes) $ Left
        ("season base must be one of the themes, " ++ intercalate ", " themes ++ ": " ++ seasonBase s)

configRules :: Rules ()
configRules = match ("site.yaml" .||. fromGlob registryPath) $ compile getResourceBody

loadConfig :: Compiler SiteConfig
loadConfig = do
    registry <- loadBody (fromFilePath registryPath)
    site     <- loadBody "site.yaml"
    either fail pure (decodeConfig (utf8 registry) (utf8 site))
  where utf8 = TE.encodeUtf8 . T.pack

-- ---------------------------------------------------------------------------
-- Switches
-- ---------------------------------------------------------------------------

-- | The engine's switch registry, read from the site's root as the build
--   runs there (tools/sitelib.py reads the same file).
registryPath :: FilePath
registryPath = "engine/switches.yaml"

-- | One switch of the registry: its default, what it needs, the section
--   and standalone-page contexts it owns, its routes and its assets; its
--   kind and description are checked, not kept.
data SwitchSpec = SwitchSpec
    { switchDefault  :: Bool
    , switchNeeds    :: [String]
    , switchNeedsAny :: [String]
    , switchSection  :: Maybe String
    , switchContexts :: [String]
    , switchRoutes   :: [String]
    , switchAssets   :: [String]
    , switchProviders :: [String]
    }

instance FromJSON SwitchSpec where
    parseJSON = withObject "switch" $ \o -> do
        onlyKeys ["kind", "default", "needs", "needs-any", "section", "contexts", "routes", "assets", "providers", "about"] o
        kind <- o .: "kind"
        unless (kind `elem` ["capability", "generated", "interface" :: String]) $
            fail ("a switch's kind is capability, generated or interface, not " ++ kind)
        _ <- o .: "about" :: Parser String
        spec <- SwitchSpec <$> o .: "default" <*> o .:? "needs" .!= [] <*> o .:? "needs-any" .!= []
                           <*> o .:? "section" <*> o .:? "contexts" .!= [] <*> o .:? "routes" .!= []
                           <*> o .:? "assets" .!= [] <*> o .:? "providers" .!= []
        forM_ (switchSection spec) $ \dir -> unless (dir `elem` sectionRoutes) $
            fail ("a switch's section is one the engine routes, not " ++ dir)
        forM_ (switchContexts spec) $ \name -> unless (name `elem` map pageKindName [minBound .. maxBound]) $
            fail ("a switch's contexts are standalone-page contexts, not " ++ name)
        forM_ (switchRoutes spec) $ \path -> unless ("/" `isPrefixOf` path && safePath (drop 1 path)) $
            fail ("a switch's routes are paths on the site, not " ++ path)
        forM_ (switchAssets spec) $ \glob -> unless (safePath glob) $
            fail ("a switch's assets are paths under static/, not " ++ glob)
        pure spec

-- | The site's switches: those its site.yaml sets, over the registry's
--   defaults. A switch the registry lacks, or one on without what it
--   needs (all of @needs@, one of @needs-any@), is refused here, and only
--   here: the tools resolve without checking.
resolveSwitches :: Map.Map String SwitchSpec -> Map.Map String Bool -> Either String (Map.Map String Bool)
resolveSwitches registry set = do
    let dangling = [ name ++ " needs " ++ other
                   | (name, spec) <- Map.toList registry
                   , other <- switchNeeds spec ++ switchNeedsAny spec
                   , not (Map.member other registry) ]
    unless (null dangling) $
        Left (registryPath ++ ": no such switch: " ++ intercalate "; " dangling)
    let unknown = Map.keys (Map.difference set registry)
    unless (null unknown) $
        Left ("switches: not in " ++ registryPath ++ ": " ++ intercalate ", " unknown)
    let resolved = Map.union set (Map.map switchDefault registry)
        on name  = Map.findWithDefault False name resolved
    forM_ (Map.toList registry) $ \(name, spec) -> when (on name) $ do
        let missing = filter (not . on) (switchNeeds spec)
        unless (null missing) $
            Left ("switches: " ++ name ++ " needs " ++ intercalate ", " missing)
        unless (null (switchNeedsAny spec) || any on (switchNeedsAny spec)) $
            Left ("switches: " ++ name ++ " needs one of " ++ intercalate ", " (switchNeedsAny spec))
    pure resolved

-- | The sections the engine routes, as the site has them. A section of
--   writing is the site's when site.yaml lists it. A section a switch owns
--   is the site's only with that switch on: then site.yaml must list it;
--   with it off, no section entry may name it. A feed carries only
--   sections the site has, and no section is at the address of a page a
--   switch that is on generates.
switchedSections :: Map.Map String SwitchSpec -> Map.Map String Bool -> SiteConfig -> Either String ()
switchedSections registry on cfg = do
    let owners = Map.fromList [ (dir, name) | (name, spec) <- Map.toList registry
                                            , Just dir <- [switchSection spec] ]
        offSwitch dir = mfilter (not . flip (Map.findWithDefault False) on) (Map.lookup dir owners)
        dirs    = map sectionDir (siteSections cfg)
        missing = [ dir | (dir, name) <- Map.toList owners, Map.findWithDefault False name on
                        , dir `notElem` dirs ]
        fed     = nub [ sectionName s | f <- siteFeeds cfg, s <- feedSections f ]
        named   = nub (dirs ++ fed)
        refused = [ dir ++ " (the " ++ name ++ " switch is off)"
                  | dir <- named, Just name <- [offSwitch dir] ]
        unlisted = [ dir | dir <- fed, dir `notElem` dirs ]
        -- A page a switch generates (its registry @routes@: @/stats/@)
        -- is at its address before any section, with the switch on.
        taken   = [ address ++ " (the " ++ name ++ " switch's)"
                  | (name, spec) <- Map.toList registry, Map.findWithDefault False name on
                  , path <- switchRoutes spec
                  , let address = takeWhile (/= '/') (drop 1 path)
                  , address `elem` map sectionAddress (siteSections cfg) ]
    unless (null missing) $
        Left ("sections must include the engine's routed sections: " ++ intercalate ", " missing)
    unless (null refused) $
        Left ("sections and feeds name a section the engine does not route: " ++ intercalate ", " refused)
    unless (null unlisted) $
        Left ("feeds carry a section that sections does not list: " ++ intercalate ", " unlisted)
    unless (null taken) $
        Left ("section address is a page the engine generates: " ++ intercalate ", " taken)

-- | A standalone page's context a switch owns (its registry @contexts@) is
--   the site's only with that switch on.
switchedContexts :: Map.Map String SwitchSpec -> Map.Map String Bool -> SiteConfig -> Either String ()
switchedContexts registry on cfg = do
    let owners  = Map.fromList [ (context, name) | (name, spec) <- Map.toList registry
                                                 , context <- switchContexts spec ]
        refused = [ standaloneSource p ++ " (context " ++ context ++ ": the " ++ name ++ " switch is off)"
                  | p <- siteStandalone cfg
                  , let context = pageKindName (standaloneContext p)
                  , Just name <- [Map.lookup context owners]
                  , not (Map.findWithDefault False name on) ]
    unless (null refused) $
        Left ("standalone pages need their context's switch: " ++ intercalate ", " refused)

-- | site.yaml's links (the navigation, the library's see-also) to a page a
--   switch the site has off publishes (its registry @routes@; a fragment
--   or query aside), each with that switch: 'siteSwitchedLinks'.
switchedLinks :: Map.Map String SwitchSpec -> Map.Map String Bool -> SiteConfig -> [(String, String)]
switchedLinks registry on cfg =
    [ (navHref l, name)
    | l <- siteNavPrimary cfg ++ maybe [] librarySeeAlso (siteLibrary cfg)
    , Just name <- [Map.lookup (takeWhile (`notElem` ("#?" :: String)) (navHref l)) owners]
    , not (Map.findWithDefault False name on) ]
  where
    owners = Map.fromList [ (path, name) | (name, spec) <- Map.toList registry
                                         , path <- switchRoutes spec ]

-- | Whether the site has switch @name@ on. A name the registry lacks is the
--   engine's own mistake, which stops the build. The one way to ask: rules
--   with the config they read in 'preprocess', compilers with
--   'loadConfig'; only a module that already reads its files once per
--   process (ArchiveIndex) reads it so too.
switchOn :: SiteConfig -> String -> Bool
switchOn cfg name = fromMaybe (error ("switchOn: " ++ name ++ " is not in " ++ registryPath))
                              (Map.lookup name (siteSwitches cfg))

-- | @$switch-NAME$@, present when the site has switch NAME on: how a
--   template asks, where rules and compilers ask 'switchOn'. A name the
--   registry lacks stops the build, as it does there; in a context without
--   this one, every switch would read as off. @$switches-on$@ is those on,
--   space-separated, for head.html's ozy:switches (utils.js's
--   ozySite.switches): what a script may load on demand.
switchContext :: Context a
switchContext = Context $ \key _ _ -> case stripPrefix "switch-" key of
    Nothing
        | key == "switches-on" -> do
            cfg <- loadConfig
            pure (StringField (unwords [name | (name, True) <- Map.toList (siteSwitches cfg)]))
        | otherwise -> noResult ("not a switch: " ++ key)
    Just name -> do
        cfg <- loadConfig
        case Map.lookup name (siteSwitches cfg) of
            Nothing    -> fail ("a template asks for " ++ key ++ ": " ++ name ++ " is not in " ++ registryPath)
            Just True  -> pure (StringField "true")
            Just False -> noResult ("the " ++ name ++ " switch is off")

-- | @$css-NAME$@, present when the site builds stylesheet bundle NAME
--   ('EngineFiles.cssBundles'): when any of its files is in, by the
--   switches. A page links a bundle only if it is there.
bundleContext :: Context a
bundleContext = Context $ \key _ _ -> case stripPrefix "css-" key of
    Nothing   -> noResult ("not a bundle: " ++ key)
    Just name -> do
        cfg <- loadConfig
        if name `elem` map fst (bundlePlan (switchOn cfg))
            then pure (StringField "true")
            else noResult ("no " ++ name ++ " bundle")

loadFeed :: FilePath -> Compiler (SiteConfig, FeedSpec)
loadFeed path = do
    cfg <- loadConfig
    case find ((== path) . feedPath) (siteFeeds cfg) of
        Just feed -> pure (cfg, feed)
        Nothing -> fail ("site.yaml: feed removed; rebuild rules: " ++ path)

configField :: String -> (SiteConfig -> String) -> Context a
configField name get = field name $ \_ -> get <$> loadConfig

-- | The identity fields site.yaml may leave unstated ('statedField').
unstatedFields :: [String]
unstatedFields = ["site-source-repo", "site-code-license"]

-- | An identity value site.yaml may leave out (its source repository, its
--   code's license: a site whose source is not public states neither),
--   escaped; absent then, so that a template asks @$if(…)$@ before it
--   links one, and one that uses it unasked stops the build rather than
--   write an empty link. Absent from the whole of a page's context
--   ('identityOver'), not from this field alone.
statedField :: String -> (SiteConfig -> String) -> Context a
statedField name get = field name $ \_ -> loadConfig >>= \c -> case get c of
    ""    -> noResult ("site.yaml states no " ++ drop (length ("site-" :: String)) name)
    value -> pure (escapeHtml value)

-- | HTML-facing identity, escaped once at the output boundary. Keep the
-- underlying config raw for non-HTML consumers (JSON, filters, tools).
identityContext :: Context String
identityContext = mconcat [context | (_, _, context) <- identityFields]

-- | 'identityContext' before the rest of a page's context, which ends in
--   the page's own front matter. A field with no result falls through to
--   the contexts after it, so one site.yaml leaves unstated would be taken
--   from a page that names it (@site-code-license:@ in front matter, and
--   the engine's footer names and links a license the site never stated).
--   The identity is site.yaml's alone: those names stop here.
identityOver :: Context String -> Context String
identityOver rest = identityContext <> Context (\key args item ->
    if key `elem` unstatedFields
        then noResult ("site.yaml states no " ++ drop (length ("site-" :: String)) key
                       ++ ", and a page's front matter cannot")
        else unContext rest key args item)

-- | 'identityContext''s fields, by name, with a list's items' field names:
-- @site identity-fields@ prints the names, which the override contract's
-- identity group (engine/contract.yaml) must match.
identityFields :: [(String, [String], Context String)]
identityFields =
    [ (name, [], if name `elem` unstatedFields then statedField name get
                                               else configField name (escapeHtml . get))
    | (name, get) <- [("site-title", siteTitle), ("site-author", siteAuthor),
                     ("site-author-sort", siteAuthorSort), ("site-url", siteUrl),
                     ("site-host", siteHost), ("site-email", siteEmail),
                     ("site-contact-email", siteContactEmail), ("site-source-repo", siteSourceRepo),
                     ("site-code-license", siteCodeLicense),
                     ("site-signing-fingerprint", siteSigningFingerprint)] ]
    ++ [ list "site-feeds"
              [ ("feed-title", pure . escapeHtml . feedAdvertiseTitle . itemBody)
              , ("feed-url", pure . escapeHtml . ("/" ++) . feedPath . itemBody) ]
              (loadConfig >>= mapM makeItem . filter feedAdvertise . siteFeeds)
       , list "font-preloads" [("href", pure . itemBody)]
              (loadConfig >>= mapM makeItem . siteFontPreloads)
       , list "math-font-preloads" [("href", pure . itemBody)]
              (loadConfig >>= mapM makeItem . siteMathFontPreloads) ]
  where
    list name fields items =
        (name, map fst fields, listField name (mconcat [field n f | (n, f) <- fields]) items)

-- | What head.html's meta tags tell the scripts, beyond identity: the other
--   sites popups.js may ask for a preview, each name checked against the
--   registry by the loader, and what a term's popup calls the page that
--   explains the terms. And the site's own scripts, which default.html
--   loads: @$for(site-scripts)$@ with @$script-src$@, versioned.
scriptContext :: Context String
scriptContext =
       listField "site-scripts" (assetsField <> field "script-src" (pure . escapeHtml . itemBody))
           (loadConfig >>= mapM makeItem . siteScripts)
    <> field "popup-providers" (\_ -> do
           providers <- sitePopupProviders <$> loadConfig
           if null providers then noResult "no popup-providers" else return (unwords providers))
    <> configField "epistemic-about-label" (escapeHtml . siteEpistemicAboutLabel)

-- | The navigation the templates loop over, escaped like 'identityContext':
--   @nav-primary@ (@$label$@, @$href$@) and @nav-portals@ (@$portal-name$@,
--   @$portal-url$@), the portals alphabetically by name.
navigationContext :: Context String
navigationContext =
       listField "nav-primary" linkContext (configItems siteNavPrimary)
    <> listField "nav-portals" portalContext
           (configItems (sortOn (map toLower . portalName) . sitePortals))
  where
    configItems get = loadConfig >>= mapM makeItem . get
    linkContext = field "label" (pure . escapeHtml . navLabel . itemBody)
               <> field "href" (pure . escapeHtml . navHref . itemBody)
    portalContext = field "portal-name" (pure . escapeHtml . portalName . itemBody)
                 <> field "portal-url" (pure . escapeHtml . (\t -> "/" ++ t ++ "/") . portalTag . itemBody)

-- | site.yaml's seasons, escaped like 'identityContext', for head.html's
--   metas and stylesheets and the Settings buttons: @$for(seasons)$@ with
--   @$season-id$@, @$season-label$@, @$season-base$@, @$season-from$@,
--   @$season-to$@, @$season-stylesheet$@ and @$season-script$@ (absent when
--   the season has none, so @$if(season-script)$@ asks).
seasonContext :: Context String
seasonContext = listField "seasons" fields (loadConfig >>= mapM makeItem . siteSeasons)
  where
    -- A loop's context is its own: the season's paths need the version too.
    fields = assetsField <> mconcat
        [ field name (pure . escapeHtml . get . itemBody)
        | (name, get) <- [ ("season-id", seasonId), ("season-label", seasonLabel)
                         , ("season-base", seasonBase), ("season-from", seasonFrom)
                         , ("season-to", seasonTo), ("season-stylesheet", seasonStylesheet) ] ]
        <> field "season-script"
               (maybe (noResult "season has no script") (pure . escapeHtml) . seasonScript . itemBody)

-- | site.yaml's reader-settings, for head.html's metas and the Settings
--   rows: @$for(reader-settings)$@ with @$setting-id$@, @$setting-label$@,
--   @$setting-options$@ (the ids, spaced) and @$for(setting-choices)$@,
--   each @$choice-setting$@, @$choice-id$@ and @$choice-label$@.
readerSettingContext :: Context String
readerSettingContext = listField "reader-settings" fields (loadConfig >>= mapM makeItem . siteReaderSettings)
  where
    fields = field "setting-id" (pure . readerId . itemBody)
          <> field "setting-label" (pure . escapeHtml . readerLabel . itemBody)
          <> field "setting-options" (pure . unwords . readerOptions . itemBody)
          <> listFieldWith "setting-choices" choice
                 (\item -> mapM makeItem [ (readerId (itemBody item), option)
                                         | option <- readerOptions (itemBody item) ])
    choice = field "choice-setting" (pure . fst . itemBody)
          <> field "choice-id" (pure . snd . itemBody)
          <> field "choice-label" (pure . escapeHtml . themeLabel . snd . itemBody)

manifestRules :: Rules ()
manifestRules = create ["site.webmanifest"] $ do
    route idRoute
    compile $ do
        cfg <- loadConfig
        let jsonString = T.unpack . TE.decodeUtf8 . LBS.toStrict . encode
            ctx = mconcat [constField name (jsonString value)
                          | (name, value) <- manifestValues (siteManifest cfg)]
        makeItem ("" :: String) >>= loadAndApplyTemplate "templates/site.webmanifest" ctx

-- | Hakyll interpolates these into its feed templates as they are ("field
--   values are not escaped", @Hakyll.Web.Feed@), so a title such as
--   @Art & photography@ would make the feed invalid XML. Each is escaped
--   here, at the one place configuration meets the feed.
atomConfig :: SiteConfig -> FeedSpec -> FeedConfiguration
atomConfig c f = FeedConfiguration
    { feedTitle = escapeHtml (feedName f), feedDescription = escapeHtml (feedSummary f)
    , feedAuthorName = escapeHtml (siteAuthor c), feedAuthorEmail = escapeHtml (siteEmail c)
    , feedRoot = escapeHtml (siteUrl c) }

-- | Render a configured Atom feed, giving an empty one a valid @\<updated\>@.
--
--   Hakyll's 'renderAtom' derives the feed-level @updated@ from the first
--   item and falls back to the literal string @Unknown@ when the item list
--   is empty (@Hakyll.Web.Feed.renderFeed@). @Unknown@ is not an RFC 3339
--   timestamp: the feed is invalid, and the artifact gate
--   (@tools\/check-site.py@) rejects the build. A feed with no entries yet
--   is a legitimate state for any section of any site, so every empty feed
--   is kept and given the build time: honest, well formed, and it stops
--   changing the moment the first entry lands and a real date takes over.
--   A populated feed is never restamped.
--
--   The templates are Hakyll's own (@data\/templates\/atom.xml@ and
--   @atom-item.xml@, which it doesn't export), the entry's with its own
--   authors added ('entryAuthorsField'); an entry with none comes out as
--   Hakyll's would.
renderSiteFeed :: SiteConfig -> FeedSpec -> Context String -> [Item String]
               -> Compiler (Item String)
renderSiteFeed c f ctx items = do
    feedTemplate  <- loadBody "templates/atom.xml"
    entryTemplate <- loadBody "templates/atom-entry.xml"
    feed <- renderAtomWithTemplates feedTemplate entryTemplate (atomConfig c f)
                (ctx <> entryAuthorsField c) items
    if not (null items) then pure feed else do
        stamp <- unsafeCompiler $
            formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime
        pure (fmap (replaceFirst "<updated>Unknown</updated>"
                                 ("<updated>" ++ stamp ++ "</updated>")) feed)

-- | An entry's own authors, which 'renderSiteFeed' adds to its caller's
--   context. An Atom entry with no author has the feed's (RFC 4287, 4.1.2),
--   which is the site's author, so one whose credit is anyone else names
--   them. An entry the site's author wrote alone has none, and comes out as
--   it did before there were any.
entryAuthorsField :: SiteConfig -> Context String
entryAuthorsField c = listFieldWith "entry-authors"
    (field "entry-author" (return . escapeHtml . itemBody)) $ \item -> do
        credit <- itemCredit (siteAuthor c) <$> getMetadata (itemIdentifier item)
        return [Item (fromFilePath "") name | credit /= [siteAuthor c], name <- credit]

-- | Replace the first occurrence of a literal substring. Returns the
--   input unchanged when the needle is absent.
replaceFirst :: String -> String -> String -> String
replaceFirst needle replacement = go
  where
    go [] = []
    go s@(c:cs) = case stripPrefix needle s of
        Just rest -> replacement ++ rest
        Nothing   -> c : go cs

-- | An includable GNU make fragment. Immediate defines keep '#' literal;
-- doubling '$' prevents make expansion, and an empty expression protects a
-- trailing backslash from consuming the newline. These are make values,
-- not shell-quoted arguments. JSON carries the complete typed config.
configMake :: SiteConfig -> String
configMake c = concatMap define
    ([("SITE_" ++ map (\x -> if x == '-' then '_' else toUpper x) k, v)
      | (k, v) <- identityValues c]
     ++ [("SITE_SIGNING_FINGERPRINT", siteSigningFingerprint c),
         ("SITE_FEEDS", unwords (map feedPath (siteFeeds c))),
         ("SITE_CONFIG_JSON", T.unpack (TE.decodeUtf8 (LBS.toStrict (encode c))))])
  where
    define (name, value) = "define " ++ name ++ " :=\n"
        ++ concatMap (\x -> if x == '$' then "$$" else [x]) value
        ++ "$(subst ,,)\nendef\n"
