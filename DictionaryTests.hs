module DictionaryTests where

import Test.QuickCheck
import Dictionary
import Data.List (nubBy, sortOn)
import Data.List (foldl')

-- Removes earlier duplicates, keeps last occurrence
removeDuplicatesKeepLast :: Eq a => [(a, b)] -> [(a, b)]
removeDuplicatesKeepLast = reverse . nubBy (\(k1, _) (k2, _) -> k1 == k2) . reverse

main :: IO ()
main = do
    quickCheck prop_insertLookupMultipleEntries
    quickCheck prop_insertThenRemove
    quickCheck prop_dictionaryDisplayEntries
    return ()

-- Property: All inserted key-value pairs can be looked up correctly
prop_insertLookupMultipleEntries :: [(Int, String)] -> Property
prop_insertLookupMultipleEntries kvs =
    let dict = foldl' (\d (k, v) -> dictionaryInsert k v d) emptyDictionary kvs
        finalKVs = removeDuplicatesKeepLast kvs
    in conjoin [ dictionaryLookup k dict === Just v | (k, v) <- finalKVs ]

prop_insertThenRemove :: [(Int, String)] -> Property
prop_insertThenRemove kvs =
  case removeDuplicatesKeepLast kvs of
    [] -> property True  -- trivially holds for empty list
    (keyToRemove, _) : rest ->
      let dict = foldl' (\d (k, v) -> dictionaryInsert k v d) emptyDictionary ( (keyToRemove, undefined) : rest)
          dictAfterRemove = dictionaryRemove keyToRemove dict
      in conjoin $
           [dictionaryLookup keyToRemove dictAfterRemove === Nothing] ++
           [dictionaryLookup k dictAfterRemove === Just v | (k, v) <- rest]

-- Property-based test for dictionaryDisplayEntries
prop_dictionaryDisplayEntries :: [(Int, String)] -> Property
prop_dictionaryDisplayEntries kvs =
    let 
        finalKVs = removeDuplicatesKeepLast kvs
        dict = foldl' (\d (k, v) -> dictionaryInsert k v d) emptyDictionary finalKVs
        sortedKVs = sortOn fst finalKVs
        expectedOutput = unlines [ "Key: " ++ show k ++ " Item: " ++ v | (k, v) <- sortedKVs ]
    in dictionaryDisplayEntries dict === expectedOutput



