{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE OverloadedStrings #-}
-- | External link classification.
--
--   Walks all @Link@ inlines and:
--   * Adds @class="link-external"@ to any link to another host
--     ('HtmlUrls.linkTarget' says which those are), with
--     @target="_blank" rel="noopener noreferrer"@ and the host's brand
--     icon in @data-link-icon@ (see 'iconForHost' for the full list).
--   * Adds @class="link-internal"@ and the site's own icon to a link to
--     a page or a file of this site.
module Filters.Links (apply, pdfViewerTarget) where

import           Data.Text            (Text)
import qualified Data.Text            as T
import           Text.Pandoc.Definition
import           Text.Pandoc.Shared   (stringify)
import           Text.Pandoc.Walk     (walk)
import           Config               (SiteConfig (..), siteOwnHosts, switchOn)
import           HtmlUrls             (LinkTarget (..), linkTarget)
import           Utils                (isPdfUrl, pdfViewerUrl)

-- | Apply link classification to the entire document.
--   Two passes: PDF links first (rewrites href to the viewer URL and tags
--   the anchor @pdf-link@), then general classification. The second pass
--   explicitly skips anchors the PDF pass already claimed — the viewer URL
--   is root-relative, so without that guard it would also be classified as
--   an internal page link and get double chrome. Finally, author-marked
--   spans collect the classified icons at the end of their passage.
apply :: SiteConfig -> Pandoc -> Pandoc
apply cfg = walk deferIcons . walk (classifyLink cfg)
          . walk (classifyPdfLink (switchOn cfg "pdf-viewer"))

-- | An author-marked span owns the trailing icons for its inline links.
-- Keep the original anchors (and their popup metadata) in the prose, and
-- emit independently named anchors after the span's closing punctuation.
-- Notes and nested opt-in spans own their links; never collect those here.
deferIcons :: Inline -> Inline
deferIcons (Span attr@(_, classes, _) ils)
    | "link-icons-end" `elem` classes =
        let (body, icons) = collectIcons ils
        in Span attr (body ++ [Span ("", ["link-icons-tail"], [])
                              (Str "\x2060" : icons) | not (null icons)])
deferIcons x = x

collectIcons :: [Inline] -> ([Inline], [Inline])
collectIcons ils = let (body, icons) = unzip (map collect ils)
                   in (body, concat icons)
  where
    collect (Link (ident, classes, kvs) label target@(url, _))
        | lookup "data-link-icon-type" kvs == Just "svg"
        , "link-icon-deferred" `notElem` classes
        , "link-icon-end" `notElem` classes =
            let name = T.strip (stringify label)
                iconAttrs = ("", classes ++ ["link-icon-end"],
                    ("aria-label", if T.null name then url else name)
                    : filter ((/= "aria-label") . fst) kvs)
            in (Link (ident, classes ++ ["link-icon-deferred"], kvs) label target,
                [Link iconAttrs [] target])
    collect x@(Span (_, classes, _) _)
        | any (`elem` classes) ["link-icons-end", "link-icons-tail"] = (x, [])
    collect (Span attr xs)    = descend (Span attr) xs
    collect (Emph xs)         = descend Emph xs
    collect (Underline xs)    = descend Underline xs
    collect (Strong xs)       = descend Strong xs
    collect (Strikeout xs)    = descend Strikeout xs
    collect (Superscript xs)  = descend Superscript xs
    collect (Subscript xs)    = descend Subscript xs
    collect (SmallCaps xs)    = descend SmallCaps xs
    collect (Quoted kind xs) = descend (Quoted kind) xs
    collect (Cite refs xs)    = descend (Cite refs) xs
    collect x                = (x, [])
    descend ctor xs = let (body, icons) = collectIcons xs
                      in (ctor body, icons)

-- | Rewrite root-relative PDF links to open via the vendored PDF.js viewer.
--   Preserves the original path in @data-pdf-src@ so the popup thumbnail
--   provider can locate the corresponding @.thumb.png@ file.
--   Skips links that are already pointing at the viewer (idempotent).
--
--   Handles fragment identifiers (e.g. @/papers/foo.pdf#page=5@): the
--   fragment is stripped before the @.pdf@ suffix check and re-attached
--   after the viewer URL so PDF.js's anchor handling works. @viewer@ is
--   the pdf-viewer switch: without it the link keeps its class and source
--   (its popup) and goes to the PDF itself.
classifyPdfLink :: Bool -> Inline -> Inline
classifyPdfLink viewer (Link (ident, classes, kvs) ils (url, title))
    | "pdf-link" `notElem` classes
    , Just (viewerUrl, path) <- pdfViewerTarget viewer url =
        let classes'  = classes ++ ["pdf-link"]
            kvs'      = kvs ++ [("data-pdf-src", path)]
        in  Link (ident, classes', kvs') ils (viewerUrl, title)
classifyPdfLink _ x = x

-- | For a root-relative PDF URL, the URL to link to (fragment kept) and
--   the bare path for @data-pdf-src@; Nothing for anything else. With
--   @viewer@ (the pdf-viewer switch) the link opens the PDF.js viewer, and
--   otherwise the PDF itself. Body links and the bibliography's titles
--   ('Citations') both open this way.
pdfViewerTarget :: Bool -> Text -> Maybe (Text, Text)
pdfViewerTarget viewer url
    | "/" `T.isPrefixOf` url, isPdfUrl (T.unpack url) =
        let (path, fragment) = T.break (== '#') url
            target | viewer    = T.pack (pdfViewerUrl (T.unpack path))
                   | otherwise = path
        in  Just (target <> fragment, path)
    | otherwise = Nothing

classifyLink :: SiteConfig -> Inline -> Inline
classifyLink _ l@(Link (_, classes, _) _ _)
    -- Source-ref links are owned by Filters.SourceRefs: they keep the
    -- inline-code chrome of their body, must not receive an external
    -- brand icon stamp, and have their own popup provider. Leave them
    -- entirely alone.
    | "source-ref" `elem` classes = l
    -- PDF links were already rewritten to the (root-relative) viewer URL
    -- and given their own chrome by 'classifyPdfLink' in the preceding
    -- pass; without this guard they would be double-classified as
    -- internal page links.
    | "pdf-link" `elem` classes = l
classifyLink cfg (Link (ident, classes, kvs) ils (url, title)) =
    case linkTarget (siteOwnHosts cfg) (T.unpack url) of
        OtherHost host -> marked "link-external"
                              [ ("target",              "_blank")
                              , ("rel",                 "noopener noreferrer")
                              , ("data-link-icon",      iconForHost cfg (T.pack host))
                              , ("data-link-icon-type", "svg") ]
        SitePage _     -> internal
        SiteFile _     -> internal
        -- A fragment or a query of the page itself, and mailto: and its
        -- like, are left as written.
        SamePage       -> unmarked
        OtherScheme    -> unmarked
  where
    unmarked     = Link (ident, classes, kvs) ils (url, title)
    marked c new = Link (ident, classes ++ [c], kvs ++ new) ils (url, title)
    -- The site's own, a page or a file: its address written whole
    -- (@https:\/\/host\/x@ on the configured host, with or without
    -- @www.@) is as much the site's as a path is. A sibling subdomain such
    -- as the forge is another host, and gets its brand icon.
    internal     = marked "link-internal"
                       [ ("data-link-icon",      "internal")
                       , ("data-link-icon-type", "svg") ]
classifyLink _ x = x

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Icon name for a link to @host@, matching a file in
--   /images/link-icons/<name>.svg.
--
--   Matches on the URL's host only, never on the full URL — a path like
--   @https://example.org/why-x.com-failed@ must not get the Twitter
--   icon. A host with no icon of its own gets the generic one.
iconForHost :: SiteConfig -> Text -> Text
iconForHost cfg host
    -- Scholarly / reference
    | m "wikipedia.org"        = "wikipedia"
    | m "mtg.wiki"             = "mtgwiki"
    | m "scryfall.com"         = "scryfall"
    | m "arxiv.org"            = "arxiv"
    | m "doi.org"              = "doi"
    | m "worldcat.org"         = "worldcat"
    | m "orcid.org"            = "orcid"
    | m "scholar.google.com"   = "google-scholar"
    | m "archive.org"          = "internet-archive"
    -- Code / software
    | m "github.com"           = "github"
    | not (null (siteForgeHost cfg))
    , m (T.pack (siteForgeHost cfg)) = "forgejo"
    | m "tensorflow.org"       = "tensorflow"
    | m "kaggle.com"           = "kaggle"
    -- AI companies (consumer products share a brand icon with the lab)
    | m "anthropic.com"        = "anthropic"
    | m "claude.ai"            = "anthropic"
    | m "openai.com"           = "openai"
    | m "chatgpt.com"          = "openai"
    -- Social / media
    | m "twitter.com"          = "twitter"
    | m "x.com"                = "twitter"
    | m "reddit.com"           = "reddit"
    | m "youtube.com"          = "youtube"
    | m "youtu.be"             = "youtube"
    | m "tiktok.com"           = "tiktok"
    | m "substack.com"         = "substack"
    | m "news.ycombinator.com" = "hacker-news"
    | m "lesswrong.com"        = "lesswrong"
    -- News
    | m "nytimes.com"          = "new-york-times"
    -- Institutions
    | m "nasa.gov"             = "nasa"
    | m "apple.com"            = "apple"
    | otherwise                = "external"
  where
    -- Label-suffix match: the host is the domain itself or a subdomain
    -- of it. Never fires on a lookalike label (@notx.com@) or on text
    -- in the path or query.
    m d = host == d || ("." <> d) `T.isSuffixOf` host
