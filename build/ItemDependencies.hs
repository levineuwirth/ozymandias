{-# LANGUAGE GHC2021 #-}
-- | Each item's dependencies, kept once each.
--
--   Hakyll keeps every dependency a compiler tells it of, a repeated one
--   as often as it is told, and the next build matches each pattern kept
--   against every item. A template that uses @$assets$@ twice tells it
--   twice, and a page of photographs asks about the same few state files
--   ("DerivedImages") for every image and width: one site's cache held
--   83,054 patterns, 109 of them distinct, and a build that changed
--   nothing spent most of its time matching them again.
--
--   'dependenciesOnce' drops the repeats of one item's as its compiler
--   finishes, wherever they were told. The same pattern told with other
--   matches is another dependency, and is kept.
--
--   Uses Hakyll's exposed "Hakyll.Core.Rules.Internal" and
--   "Hakyll.Core.Compiler.Internal", as "RouteCheck" and "DerivedImages"
--   do; a Hakyll release that changes them fails to compile here.
module ItemDependencies
    ( dependenciesOnce
    , keptDependencies
    ) where

import           Control.Monad.Writer          (censor)
import           Data.Binary                   (encode)
import qualified Data.Map.Strict               as Map
import           Hakyll                        (Compiler, Identifier)
import           Hakyll.Core.Compiler.Internal (Compiler (..), CompilerResult (..), CompilerWrite (..))
import           Hakyll.Core.Dependencies      (Dependency, DependencyFacts)
import           Hakyll.Core.Rules.Internal    (RuleSet (..), Rules (..))
import qualified Hakyll.Core.Store             as Store

-- | The rules, each item's compiler telling Hakyll of a dependency once.
dependenciesOnce :: Rules a -> Rules a
dependenciesOnce (Rules m) = Rules (censor once m)
  where
    once rs = rs { rulesCompilers = map (fmap toldOnce) (rulesCompilers rs) }

-- | A compiler stops at each snapshot it saves and each item it waits for,
--   and hands on what it has told so far: the repeats go when it is done.
toldOnce :: Compiler a -> Compiler a
toldOnce (Compiler run) = Compiler (fmap settled . run)
  where
    settled result = case result of
        CompilerDone x w      -> let kept = distinct (compilerDependencies w)
                                 in kept `seq` CompilerDone x w { compilerDependencies = kept }
        CompilerSnapshot s c  -> CompilerSnapshot s (toldOnce c)
        CompilerRequire ids c -> CompilerRequire ids (toldOnce c)
        CompilerError e       -> CompilerError e

-- | By what Hakyll stores of each: 'Dependency' has no 'Eq'.
distinct :: [Dependency] -> [Dependency]
distinct ds = Map.elems (Map.fromList [ (encode d, d) | d <- ds ])

-- | What the last build kept in the store at @dir@, by item; nothing where
--   there is no store. For @site list-dependencies@ and the tests.
keptDependencies :: FilePath -> IO [(Identifier, [Dependency])]
keptDependencies dir = do
    store <- Store.new False dir
    found <- Store.get store ["Hakyll.Core.Runtime.run", "facts"]
    pure $ case found of
        Store.Found facts -> Map.toList (facts :: DependencyFacts)
        _                 -> []
