{-# LANGUAGE GHC2021 #-}
-- | The URLs in a piece of HTML's attributes, read and rewritten where
--   they stand.
--
--   Hakyll's @withUrls@ parses the HTML and writes it out again, which
--   respells what it did not change (entities, quotes, empty elements).
--   This cuts the string at the values of the attributes that hold a URL
--   and leaves every other character as it was written, so rewriting a
--   feed entry's relative URLs changes those URLs and nothing else.
--
--   It reads tags, not documents: a comment and the text of a @script@
--   or @style@ element are passed over whole, and a value without quotes
--   is read to the next space.
module HtmlUrls
    ( urlsIn
    , mapUrls
    , mapUrlsRead
    , attributeValues
    , relativizeUrlsWith
    , isRelative
    , resolveAgainst
    , LinkTarget (..)
    , linkTarget
    ) where

import           Data.Char       (isAlpha, isAlphaNum, isSpace, ord, toLower)
import           Data.List       (intercalate, isPrefixOf, isSuffixOf)
import           Data.Maybe      (fromMaybe, isNothing, listToMaybe)
import qualified Data.Text       as T
import           Text.Pandoc.XML (fromEntities)

-- | A stretch of the source kept as written, or a URL attribute's value.
data Piece = Kept String | Value String (Maybe Char) String   -- ^ attribute (lower case), its quote, value

-- | The attributes whose value is a URL, and the one whose value is a
--   list of them (@srcset@: candidates, each a URL and then an optional
--   width or density, read as 'srcsetCandidates' reads them).
urlAttributes :: [String]
urlAttributes = ["src", "href", "poster", "data", "srcset"]

-- | Every URL the HTML's attributes name, in order, as a reader of the
--   HTML has it: an attribute's value is text, so its character
--   references are read (@A&amp;B.webp@ names @A&B.webp@). 'mapUrls'
--   leaves them as written, since what it writes is HTML again.
urlsIn :: String -> [String]
urlsIn html = concat [ candidates name value | Value name _ value <- pieces html ]
  where
    -- The whole value first: a reference may write the space or the
    -- comma a srcset is cut at (@art.webp&#32;1x@).
    candidates "srcset" value = [ url | (_, url, _) <- fst (srcsetCandidates (readValue value)) ]
    candidates _        value = [trim (readValue value)]

-- | An attribute's value as text: its character references read.
readValue :: String -> String
readValue = T.unpack . fromEntities . T.pack

-- | The value of every @name@ attribute (lower case) in the HTML, read:
--   @id='here'@ and @id="r&amp;d"@ name the anchors @here@ and @r&d@.
attributeValues :: String -> String -> [String]
attributeValues name html = [ readValue v | Value _ _ v <- piecesFor [name] html ]

-- | The HTML with every URL in its attributes given to @f@.
mapUrls :: (String -> String) -> String -> String
mapUrls f = concatMap piece . pieces
  where
    piece (Kept s)             = s
    piece (Value "srcset" _ v) = let (cs, trailer) = srcsetCandidates v
                                 in  concat [ lead ++ f url ++ rest | (lead, url, rest) <- cs ] ++ trailer
    piece (Value _ _ v)        = let (lead, body) = span isSpace v
                                     (url, rest)  = (trimEnd body, drop (length (trimEnd body)) body)
                                 in  lead ++ f url ++ rest

-- | 'mapUrls' for a rewrite that reads each URL as a browser does: @f@
--   is given the URL with its character references read, and answers
--   'Nothing' to leave the value exactly as written, or the URL to write
--   in its place. Classifying the written value instead takes
--   @&#47;essays/c/@, which is rooted, for a relative path.
--
--   The value is read first and then taken apart as a browser takes it:
--   a URL loses the spaces and control characters around it and any tab
--   or newline inside it (the URL parser's own trimming), so
--   @&#32;/essays/c/@ is rooted; a @srcset@ is read whole before it is cut
--   into candidates ('srcsetCandidates'), since a reference may write its
--   separators (@a.svg&#32;1x&#44; b.svg 2x@) or a comma inside a URL
--   (@lake&#44;summer.svg@). If any candidate changes, the whole value is
--   written again, each URL as it reads (a @data:@ URL keeps the comma it
--   needs). What is written is escaped for where it stands: @&@ and the
--   value's own quote, or, in a value without quotes, also a space or a
--   @>@, which would end it (@href=field&#32;notes.txt@).
mapUrlsRead :: (String -> Maybe String) -> String -> String
mapUrlsRead f = concatMap piece . pieces
  where
    piece (Kept s) = s
    piece (Value "srcset" quoted v) =
        let (candidates, trailer) = srcsetCandidates (readValue v)
            changed               = [ f url | (_, url, _) <- candidates ]
        in  if all isNothing changed then v
            else escapeFor quoted (concat
                    [ lead ++ fromMaybe url new ++ rest
                    | ((lead, url, rest), new) <- zip candidates changed ] ++ trailer)
    piece (Value _ quoted v) =
        let text          = readValue v
            (lead, body)  = span isUrlSpace text
            url           = reverse (dropWhile isUrlSpace (reverse body))
            trail         = drop (length url) body
        in  maybe v (\new -> escapeFor quoted (lead ++ new ++ trail))
                    (f (filter (`notElem` "\t\n\r") url))
    -- What the URL parser strips from either end: C0 controls and space.
    isUrlSpace c = c <= ' '
    escapeFor quote = concatMap escape
      where
        escape c
            | c == '&' || Just c == quote = "&#" ++ show (ord c) ++ ";"
            | quote == Nothing && (isSpace c || c `elem` ("\"'>" :: String)) = "&#" ++ show (ord c) ++ ";"
            | otherwise = [c]

-- | Every URL rooted at the site (@\/essays\/@, not @\/\/host\/@) made
--   relative to a page whose path to the site root is @root@ (@..\/..@),
--   as Hakyll's @relativizeUrlsWith@ does, but reading each URL as
--   'mapUrlsRead' reads it: a srcset by the HTML standard's parser, so
--   @\/essays\/a\/lake,summer.svg 1x@ is one candidate, where Hakyll's cuts
--   it at the comma. Everything it does not change is left as written;
--   Hakyll's wrote the whole page out again through TagSoup.
relativizeUrlsWith :: String -> String -> String
relativizeUrlsWith root = mapUrlsRead $ \u ->
    if "/" `isPrefixOf` u && not ("//" `isPrefixOf` u) then Just (root ++ u) else Nothing

-- | A @srcset@ value's candidates as the HTML standard parses them
--   ("parsing a srcset attribute"): each is the separators before it
--   (whitespace and commas), its URL (everything up to whitespace, less
--   any commas it ends with) and what follows (those commas, or its
--   descriptors up to a comma outside parentheses); then whatever trails
--   the last. A comma inside a URL is the URL's: @lake,summer.svg 1x@ is
--   one candidate. The pieces put back together are the value.
srcsetCandidates :: String -> ([(String, String, String)], String)
srcsetCandidates value
    | null body = ([], lead)
    | otherwise = ((lead, url, rest) : more, trailer)
  where
    (lead, body)    = span (\c -> isHtmlSpace c || c == ',') value
    (word, after)   = break isHtmlSpace body
    url             = reverse (dropWhile (== ',') (reverse word))
    commas          = drop (length url) word
    (rest, next)
        | null commas = descriptors False "" after
        | otherwise   = (commas, after)
    (more, trailer) = srcsetCandidates next
    -- Up to a comma outside parentheses, which begins the next separators.
    descriptors _ acc []              = (reverse acc, [])
    descriptors False acc s@(',' : _) = (reverse acc, s)
    descriptors inParens acc (c : cs) =
        descriptors (if c == '(' then True else if c == ')' then False else inParens) (c : acc) cs
    isHtmlSpace c = c `elem` (" \t\n\f\r" :: String)

-- | Is this a reference to be resolved against the page that makes it:
--   not a URL with a scheme, not rooted at the site or the host, and not
--   only a fragment or a query of the page itself?
isRelative :: String -> Bool
isRelative url = case url of
    []      -> False
    (c : _) -> c `notElem` "/#?" && not (hasScheme url)

-- | Does the URL begin with a scheme (@https:@, @mailto:@, @tel:@)?
hasScheme :: String -> Bool
hasScheme u = case span (\c -> isAlphaNum c || c `elem` "+-.") u of
    (c : _, ':' : _) -> isAlpha c
    _                -> False

-- | What a link points at, as this site sees it.
data LinkTarget
    = SamePage           -- ^ the page the link is on: nothing, a fragment, or a query of it
    | SitePage String    -- ^ a page of this site, by the reference that names it
    | SiteFile String    -- ^ a file of this site that is no page
    | OtherHost String   -- ^ another host's, by its name in lower case
    | OtherScheme        -- ^ @mailto:@, @tel:@ and the rest: no address on the web
    deriving (Eq, Show)

-- | 'LinkTarget' for a link's URL, given the site's own hosts
--   ('Config.siteOwnHosts').
--
--   "Filters.Links" (which links get the site's mark, which another
--   host's) and "Backlinks" (which links join the graph of pages) each
--   had a test of their own, and the two disagreed (audit 2026-12-24,
--   H3-3): the site's own address written whole was a page to neither, a
--   data file beside a page was a page to both, and @\/\/host\/x@, @tel:@
--   and @?view=x@ were pages to the first alone.
--
--   The site's own absolute URL is a reference like any other, and comes
--   back as the rooted one it amounts to, query and fragment kept. A
--   reference names a page unless its last name, before any query or
--   fragment, has an extension other than @.html@: @\/essays\/a\/@,
--   @..\/b@ and @c.html#d@ are pages, @data.csv@ and @\/a.pdf#page=5@
--   files. (A page whose own name has a dot in it must be linked with its
--   @.html@.) Hosts are compared whole and in lower case, without
--   userinfo or port, so @example.org.attacker.example@ is not
--   @example.org@.
linkTarget :: [String] -> String -> LinkTarget
linkTarget ownHosts url
    | null url || head url `elem` "#?"  = SamePage
    | Just (host, rest) <- hostAndRest  = if host `elem` ownHosts then onSite (rooted rest)
                                          else OtherHost host
    | hasScheme url                     = OtherScheme
    | otherwise                         = onSite url
  where
    onSite ref | namesPage ref = SitePage ref
               | otherwise     = SiteFile ref
    rooted rest = if "/" `isPrefixOf` rest then rest else '/' : rest
    -- An http(s) or protocol-relative URL's host and what follows it.
    hostAndRest = do
        after <- listToMaybe [ drop (length scheme) url
                             | scheme <- ["https://", "http://", "//"]
                             , map toLower (take (length scheme) url) == scheme ]
        let (authority, rest) = break (`elem` "/?#") after
            hostPort          = reverse (takeWhile (/= '@') (reverse authority))
        Just (map toLower (takeWhile (/= ':') hostPort), rest)
    namesPage ref =
        let name = reverse (takeWhile (/= '/') (reverse (takeWhile (`notElem` "?#") ref)))
        in  name `elem` ["", ".", ".."] || case break (== '.') (reverse name) of
                (_, [])   -> True
                (ext, _)  -> map toLower (reverse ext) == "html"

-- | A relative reference from a page whose directory is at @base@ (a URL
--   or a path ending in a slash), with @.@ and @..@ taken out of the
--   path: @resolveAgainst "https:\/\/a.example\/notes\/" "..\/x.png?v=2"@
--   is @https:\/\/a.example\/x.png?v=2@. A reference cannot climb above the
--   base's first directory. A final @.@ or @..@ names a directory, so the
--   result ends in a slash, as a browser's does: @..\/c\/.@ is @c\/@.
resolveAgainst :: String -> String -> String
resolveAgainst base reference = root ++ joined ++ slash ++ tail'
  where
    (path, tail')   = break (`elem` "?#") reference
    (root, dirs)    = splitRoot base
    parts           = splitOn '/' (dirs ++ path)
    joined          = intercalate "/" (foldl step [] parts)
    slash | last parts `elem` [".", ".."], not (null joined), not ("/" `isSuffixOf` joined) = "/"
          | otherwise = ""
    step acc "."    = acc
    step acc ".."   = if null acc then [] else init acc
    step acc part   = acc ++ [part]
    -- "https://host/" is not a directory to climb out of.
    splitRoot b = case breakOn "://" b of
        Just (scheme, rest) -> let (host, after) = break (== '/') rest
                               in  (scheme ++ "://" ++ host ++ "/", drop 1 after)
        Nothing             -> if "/" `isPrefixOf` b then ("/", drop 1 b) else ("", b)

-- ---------------------------------------------------------------------------

pieces :: String -> [Piece]
pieces = piecesFor urlAttributes

-- | 'pieces', with the values of these attributes (lower case) cut out.
piecesFor :: [String] -> String -> [Piece]
piecesFor names = text [] ""
  where
    kept acc rest = [Kept (reverse acc) | not (null acc)] ++ rest

    -- Outside a tag. @ns@ is the open elements that decide how HTML
    -- parses what follows: an @svg@ or @math@ (foreign content, where
    -- @style@ and @script@ are elements like any other, @<style/>@ closes
    -- itself and a CDATA section is text), or an HTML integration point
    -- inside one, where HTML resumes: @foreignObject@, @desc@ and @title@
    -- in SVG; @mi@, @mo@, @mn@, @ms@, @mtext@, and an @annotation-xml@
    -- whose encoding is text/html or application/xhtml+xml, in MathML. A
    -- closing tag pops its own name.
    text _ acc [] = kept acc []
    text ns acc s@('<' : rest)
        | "<!--" `isPrefixOf` s                       = skip (comment s)
        | "<![CDATA[" `isPrefixOf` s, inForeign ns    = skip (through "]]>" s)
        -- What HTML reads as a bogus comment (a doctype ends the same
        -- way): to the first >.
        | ('!' : _) <- rest                           = skip (through ">" s)
        | ('?' : _) <- rest                           = skip (through ">" s)
        | ('/' : c : _) <- rest, isAlpha c =
            let (name, after) = span tagChar (drop 1 rest)
                ns'           = case ns of
                    top : below | top == map toLower name -> below
                    _                                     -> ns
            in  text ns' (reverse name ++ "/<" ++ acc) after
        | ('/' : _) <- rest                           = skip (through ">" s)
        | (c : _) <- rest, isAlpha c =
            let (name, after) = span tagChar rest
            in  attributes ns (map toLower name) Nothing (reverse name ++ '<' : acc) after
      where
        skip (passed, after) = text ns (reverse passed ++ acc) after
    text ns acc (c : rest) = text ns (c : acc) rest

    tagChar x = isAlphaNum x || x `elem` ("-:" :: String)

    inForeign (top : _) = top `elem` ["svg", "math"]
    inForeign []        = False

    -- A comment ends at -->, or at --!>; <!--> and <!---> end at once.
    comment s
        | "<!-->"  `isPrefixOf` s = splitAt 5 s
        | "<!--->" `isPrefixOf` s = splitAt 6 s
        | otherwise               = go (reverse "<!--") (drop 4 s)
      where
        go acc [] = (reverse acc, [])
        go acc r@(c : cs)
            | "-->"  `isPrefixOf` r = (reverse acc ++ "-->", drop 3 r)
            | "--!>" `isPrefixOf` r = (reverse acc ++ "--!>", drop 4 r)
            | otherwise             = go (c : acc) cs

    -- Inside an opening tag, between its attributes. @enc@ is its
    -- encoding attribute's value, read, for annotation-xml. The tag closes
    -- itself only where a / comes right before its > outside a value: the
    -- slash ending @data-dir=/icons/@ is the value's.
    attributes _ _ _ acc [] = kept acc []
    attributes ns tag enc acc ('/' : '>' : rest) = open ns tag enc True ('>' : '/' : acc) rest
    attributes ns tag enc acc ('>' : rest)       = open ns tag enc False ('>' : acc) rest
    attributes ns tag enc acc (c : rest)
        | isSpace c || c == '/' = attributes ns tag enc (c : acc) rest
    attributes ns tag enc acc s =
        let (name, after)   = break (\c -> isSpace c || c `elem` ("=>/" :: String)) s
            (gap, after')   = span isSpace after
            acc'            = reverse gap ++ reverse name ++ acc
        in case after' of
            '=' : more ->
                let (gap', more') = span isSpace more
                    acc''         = reverse gap' ++ '=' : acc'
                in  value ns tag enc (map toLower name) acc'' more'
            _ | null name -> attributes ns tag enc (reverse (take 1 after') ++ acc') (drop 1 after')
              | otherwise -> attributes ns tag enc acc' after'

    -- After the tag's >: in HTML a raw-text element's contents are not
    -- markup, whether or not its tag ends in a slash, up to its whole
    -- closing tag.
    open ns tag enc selfClosing acc rest
        | not (inForeign ns) && tag `elem` rawText =
            let (body, after) = untilClosing tag rest in text ns (reverse body ++ acc) after
        | otherwise = text ns' acc rest
      where
        ns' | selfClosing                = ns
            | tag `elem` ["svg", "math"] = tag : ns
            | integration                = tag : ns
            | otherwise                  = ns
        integration = case ns of
            "svg"  : _ -> tag `elem` ["foreignobject", "desc", "title"]
            "math" : _ -> tag `elem` ["mi", "mo", "mn", "ms", "mtext"]
                          || (tag == "annotation-xml"
                              && fmap (map toLower) enc `elem` [Just "text/html", Just "application/xhtml+xml"])
            _          -> False

    -- An attribute's value: quoted, or bare to the next space.
    value ns tag enc name acc (q : rest)
        | q `elem` ("\"'" :: String) =
            let (v, after) = break (== q) rest
            in  emit ns tag enc name (Just q) (q : acc) v (take 1 after) (drop 1 after)
    value ns tag enc name acc s =
        let (v, after) = break (\c -> isSpace c || c == '>') s
        in  emit ns tag enc name Nothing acc v "" after
    emit ns tag enc name quoted acc v close after
        | name `elem` names = kept acc (Value name quoted v : attributes ns tag enc' (reverse close) after)
        | otherwise         = attributes ns tag enc' (reverse close ++ reverse v ++ acc) after
      where
        enc' = if name == "encoding" then Just (readValue v) else enc

    -- HTML's raw-text and escapable raw-text elements. noscript is left
    -- out: its fallback markup is relativized, as Hakyll's pass did.
    rawText = ["script", "style", "xmp", "iframe", "noembed", "noframes", "title", "textarea"]

    -- Up to (not including) the element's closing tag: @</@, its whole
    -- name in any case, then a space, a @/@ or a @>@. @</scripture>@
    -- inside a script is the script's.
    untilClosing tag = go ""
      where
        end = "</" ++ tag
        go acc [] = (reverse acc, [])
        go acc r@(c : cs)
            | map toLower (take (length end) r) == end, closes (drop (length end) r) = (reverse acc, r)
            | otherwise = go (c : acc) cs
        closes []      = True
        closes (x : _) = x `elem` ("\t\n\f\r />" :: String)

    -- Up to and including the first occurrence of @end@, or everything
    -- when there is none.
    through end s = go "" s
      where
        go acc [] = (reverse acc, [])
        go acc r@(c : cs)
            | end `isPrefixOf` r = (reverse acc ++ end, drop (length end) r)
            | otherwise          = go (c : acc) cs

splitOn :: Char -> String -> [String]
splitOn sep s = case break (== sep) s of
    (a, _ : rest) -> a : splitOn sep rest
    (a, [])       -> [a]

breakOn :: String -> String -> Maybe (String, String)
breakOn needle = go ""
  where
    go _ [] = Nothing
    go acc r@(c : cs)
        | needle `isPrefixOf` r = Just (reverse acc, drop (length needle) r)
        | otherwise             = go (c : acc) cs

trim, trimEnd :: String -> String
trim = trimEnd . dropWhile isSpace
trimEnd = reverse . dropWhile isSpace . reverse
