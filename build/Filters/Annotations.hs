{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE OverloadedStrings #-}
-- | A collapsible annotation is a native disclosure.
--
--   An author writes
--
--   > ::: {.annotation .annotation--collapsible name="Three editions"}
--   > The essay stood first in the collection of 1597 ...
--   > :::
--
--   and the page has a @\<details class="annotation-fold"\>@: one line that
--   says what is inside (a label, @Note@ unless @label=@ gives another, and
--   the name), and the body under it, closed until the reader opens it. It
--   needs no script, so it opens with scripts off, and a browser's find in
--   page and a link to an id inside it can open it too.
--
--   The stylesheet and gallery.js once had a variant with a header, a toggle
--   button and a sliding body, and no filter wrote its markup: a collapsible
--   annotation was drawn as the static box, always open (audit 2026-12-24,
--   J1-10). This is what writes it now, and that variant is gone.
--
--   * @open=true@ (or the class @open@) starts it open.
--   * An id is kept, on the @\<details\>@.
--   * Any other class the author gave is kept.
--   * A body of more than one block is marked @annotation-fold--long@: a
--     primer is read as text, at the text's size; a one-paragraph note is
--     set smaller (callouts.css).
--
--   The label and the name are read as Markdown, as the page's prose is
--   (so an apostrophe is curled and a title may be in italics), and the
--   summary is written as inlines, not as raw HTML, so the filters after
--   this one (typography, small caps) treat it as they treat any prose.
--   A static annotation is left as it is.
module Filters.Annotations (apply) where

import           Data.Text              (Text)
import qualified Data.Text              as T
import           PandocOptions          (readerOpts)
import           Text.Pandoc            (readMarkdown, runPure)
import           Text.Pandoc.Definition
import           Text.Pandoc.Walk       (walk)
import           Utils                  (escapeHtmlText)

apply :: Pandoc -> Pandoc
apply = walk (concatMap fold)

fold :: Block -> [Block]
fold (Div (ident, classes, kvs) body)
    | "annotation--collapsible" `elem` classes =
        [ RawBlock html ("<details" <> attrs <> ">")
        , Plain ([RawInline html "<summary>", labelled] ++ named ++ [RawInline html "</summary>"])
        , Div ("", ["annotation-fold-body"], []) body
        , RawBlock html "</details>"
        ]
  where
    html     = Format "html"
    kept     = filter (`notElem` ["annotation", "annotation--collapsible", "open"]) classes
    long     = [ "annotation-fold--long" | length body > 1 ]
    isOpen   = "open" `elem` classes || fmap T.toLower (lookup "open" kvs) `elem` [Just "true", Just "yes", Just "open"]
    attrs    = (if T.null ident then "" else " id=\"" <> escapeHtmlText ident <> "\"")
            <> " class=\"" <> escapeHtmlText (T.unwords ("annotation-fold" : long ++ kept)) <> "\""
            <> (if isOpen then " open" else "")
    labelled = Span ("", ["annotation-fold-label"], []) (prose (maybe "Note" id (nonEmpty "label")))
    named    = [ Span ("", ["annotation-fold-name"], []) (prose n) | Just n <- [nonEmpty "name"] ]
    nonEmpty key = case T.strip <$> lookup key kvs of
        Just v | not (T.null v) -> Just v
        _                       -> Nothing
fold block = [block]

-- | An attribute's text as inlines: one paragraph of Markdown, or failing
--   that (more than a paragraph, or a reader's error) its words as they stand.
prose :: Text -> [Inline]
prose t = case runPure (readMarkdown readerOpts t) of
    Right (Pandoc _ [Para inlines])  -> inlines
    Right (Pandoc _ [Plain inlines]) -> inlines
    _                                -> plain
  where
    plain = foldr step [] (T.words t)
    step w []   = [Str w]
    step w rest = Str w : Space : rest
