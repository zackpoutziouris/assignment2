module DictionaryTests where

import Test.QuickCheck
import Dictionary
import Data.List (nubBy)
import Data.List (foldl')

-- Removes earlier duplicates, keeps last occurrence
removeDuplicatesKeepLast :: Eq a => [(a, b)] -> [(a, b)]
removeDuplicatesKeepLast = reverse . nubBy (\(k1, _) (k2, _) -> k1 == k2) . reverse

main :: IO ()
main = do
    quickCheck prop_insertLookupMultipleEntries
    return ()

-- Property: All inserted key-value pairs can be looked up correctly
prop_insertLookupMultipleEntries :: [(Int, String)] -> Property
prop_insertLookupMultipleEntries kvs =
    let dict = foldl' (\d (k, v) -> dictionaryInsert k v d) emptyDictionary kvs
        finalKVs = removeDuplicatesKeepLast kvs
    in conjoin [ dictionaryLookup k dict === Just v | (k, v) <- finalKVs ]