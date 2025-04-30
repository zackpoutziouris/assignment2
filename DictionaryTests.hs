module DictionaryTests where

import Test.QuickCheck
import Dictionary

main :: IO ()
main = do
    quickCheck (prop_emptyLookup :: Int -> Bool)
    return ()

prop_emptyLookup :: (Ord a) => a -> Bool
prop_emptyLookup key = dictionaryLookup key (emptyDictionary :: Dictionary a String) == Nothing
