{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Sequences: a poetry or fiction collection read in a set order.
--
--   A collection's landing (@content/poetry/<collection>/index.md@) that
--   says @sequence: true@ makes its entries one work in parts, read in
--   order: a cycle of poems, the chapters of a story. Each entry gives its
--   place with @number:@ (1, 2, 3, ...). Then
--
--   * the landing lists its entries by number, first to last, rather than
--     newest first ('sequenceOrder');
--   * each entry names its set and links to the entries before and after
--     it ('sequenceFields', read by @templates/reading.html@);
--   * the section's index lists the set once, as its landing, in place of
--     its entries ('collapseSequences').
--
--   An entry with no @number:@ follows the numbered ones, in file-name
--   order. A landing that is a draft, or that has no route for another
--   reason, makes no sequence: its entries are listed and read as loose
--   pieces, which is what they are to a reader who cannot reach it.
--
--   Every read here is of metadata and routes, never of a compiled page,
--   so an entry can name its neighbours without loading them.
module Sequences
    ( sequenceFields
    , sequenceLanding
    , sequenceOrder
    , collapseSequences
    ) where

import           Control.Monad   (filterM, forM)
import qualified Data.Aeson      as A
import qualified Data.Aeson.KeyMap as KM
import           Data.List       (nub, sortOn)
import           Data.Maybe      (isJust)
import           Data.Ord        (Down (..))
import           Data.Time.Format (defaultTimeLocale)
import qualified Data.Scientific as Sci
import qualified Data.Text       as T
import           Hakyll
import           System.FilePath (takeDirectory, takeFileName, (</>))
import           Text.Read       (readMaybe)

import           Contexts        (canonicalUrlPath, createdUTCMaybe)
import           Drafts          (currentUnpublished, isUnpublished)
import           Utils           (metadataFlag)

-- | The landing of the sequence an entry belongs to, if it belongs to one:
--   the @index.md@ beside it, when that file is published and says
--   @sequence: true@. A landing is never an entry of its own sequence.
sequenceLanding :: Identifier -> Compiler (Maybe Identifier)
sequenceLanding ident
    | takeFileName path == "index.md" = return Nothing
    | otherwise = do
        routed <- published landing
        if not routed
            then return Nothing
            else do
                meta <- getMetadata landing
                return $ if metadataFlag "sequence" meta then Just landing else Nothing
  where
    path    = toFilePath ident
    landing = fromFilePath (takeDirectory path </> "index.md")

-- | A sequence's published entries, first to last.
sequenceEntries :: Identifier -> Compiler [Identifier]
sequenceEntries landing = do
    let dir = takeDirectory (toFilePath landing)
    found <- getMatches (fromGlob (dir </> "*.md"))
    entries <- filterM published [ i | i <- found, i /= landing ]
    orderByNumber entries

-- | Whether a page is published: it has a route and is not withheld as a
--   draft. A draft keeps its route ('Drafts.withoutUnpublished' drops only
--   its compiler), so the route alone would name a page that is never
--   built: a draft landing would make a sequence no one can reach, and a
--   draft entry would be linked from its neighbours.
published :: Identifier -> Compiler Bool
published ident
    | isUnpublished currentUnpublished (toFilePath ident) = return False
    | otherwise = isJust <$> getRoute ident

-- | Numbered entries by number, then the unnumbered ones by file name.
orderByNumber :: [Identifier] -> Compiler [Identifier]
orderByNumber idents = do
    keyed <- forM idents $ \i -> do
        n <- entryNumber <$> getMetadata i
        return (maybe (1 :: Int, 0, toFilePath i) (\k -> (0, k, "")) n, i)
    return (map snd (sortOn fst keyed))

-- | An entry's @number:@, written as a YAML integer or a quoted one.
entryNumber :: Metadata -> Maybe Integer
entryNumber meta = case KM.lookup "number" meta of
    Just (A.Number n) | Right i <- (Sci.floatingOrInteger n :: Either Double Integer) -> Just i
    Just (A.String s) -> readMaybe (T.unpack (T.strip s))
    _                 -> Nothing

-- | A collection landing's children in a sequence's order, or 'Nothing'
--   when the landing does not make one (and its children keep their
--   usual order).
sequenceOrder :: Identifier -> [Item a] -> Compiler (Maybe [Item a])
sequenceOrder landing items = do
    meta <- getMetadata landing
    if not (metadataFlag "sequence" meta)
        then return Nothing
        else do
            order <- orderByNumber (map itemIdentifier items)
            return (Just [ it | i <- order, it <- items, itemIdentifier it == i ])

-- | What an entry of a sequence knows of its set:
--
--   * @sequence-title@, @sequence-url@: the set's landing;
--   * @sequence-prev-title@, @sequence-prev-url@: the entry before, absent
--     on the first;
--   * @sequence-next-title@, @sequence-next-url@: the entry after, absent
--     on the last.
--
--   On a page outside any sequence every one of them is absent.
sequenceFields :: Context String
sequenceFields = mconcat
    [ landingField "sequence-title" titleOf
    , landingField "sequence-url"   urlOf
    , neighbourField "sequence-prev-title" before titleOf
    , neighbourField "sequence-prev-url"   before urlOf
    , neighbourField "sequence-next-title" after  titleOf
    , neighbourField "sequence-next-url"   after  urlOf
    ]
  where
    landingField name f = field name $ \item -> do
        ml <- sequenceLanding (itemIdentifier item)
        maybe (noResult (name ++ ": not in a sequence")) f ml

    neighbourField name pick f = field name $ \item -> do
        let ident = itemIdentifier item
        ml <- sequenceLanding ident
        case ml of
            Nothing -> noResult (name ++ ": not in a sequence")
            Just landing -> do
                entries <- sequenceEntries landing
                maybe (noResult (name ++ ": none")) f (pick ident entries)

    before i xs = lookup i (zip (drop 1 xs) xs)
    after  i xs = lookup i (zip xs (drop 1 xs))

    titleOf i = do
        meta <- getMetadata i
        return (maybe (takeFileName (toFilePath i)) id (lookupString "title" meta))
    urlOf i = maybe "/" canonicalUrlPath <$> getRoute i

-- | A section index's items with each sequence's entries replaced by the
--   sequence's landing, newest first, as Hakyll's 'recentFirst' orders
--   the loose ones. A landing dates from its own @date:@, or else from its
--   newest entry's.
collapseSequences :: [Item String] -> Compiler [Item String]
collapseSequences items = do
    tagged <- forM items $ \it -> (, it) <$> sequenceLanding (itemIdentifier it)
    let loose    = [ it | (Nothing, it) <- tagged ]
        landings = nub [ l | (Just l, _) <- tagged ]
    looseKeyed <- forM loose $ \it -> do
        t <- getItemUTC defaultTimeLocale (itemIdentifier it)
        return (t, it)
    landingKeyed <- forM landings $ \l -> do
        own <- createdUTCMaybe l
        t <- case own of
            Just t  -> return t
            Nothing -> maximum <$> mapM (getItemUTC defaultTimeLocale . itemIdentifier)
                                        [ it | (Just l', it) <- tagged, l' == l ]
        it <- load l
        return (t, it)
    -- Hakyll's 'recentFirst' reverses a stable oldest-first sort, so ties
    -- come out in reverse input order; this does the same.
    return (map snd (sortOn (Down . fst) (reverse (looseKeyed ++ landingKeyed))))
