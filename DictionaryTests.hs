module DictionaryTests where

import Test.QuickCheck
import Dictionary
import Data.List (nubBy, sortBy)
import Data.List (foldl')

-- Removes earlier duplicates, keeps last occurrence
removeDuplicatesKeepLast :: Eq a => [(a, b)] -> [(a, b)]
removeDuplicatesKeepLast = reverse . nubBy (\(k1, _) (k2, _) -> k1 == k2) . reverse

main :: IO ()
main = do
    quickCheck prop_insertLookupMultipleEntries
    quickCheck prop_insertThenRemove
    quickCheck prop_dictionaryDisplayEntriesAllCases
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

prop_dictionaryDisplayEntriesAllCases :: [(Int, String)] -> Property
prop_dictionaryDisplayEntriesAllCases kvs =
    let dict :: Dictionary Int String
        dict = foldl' (\d (k, v) -> dictionaryInsert k v d) emptyDictionary kvs
        sortedKVs = sortBy (\(k1, _) (k2, _) -> compare k1 k2) kvs
        expectedOutput = concatMap (\(k, v) -> "Key: " ++ show k ++ " Item: " ++ v ++ "\n") sortedKVs
    in conjoin
        [ -- Empty dictionary case: Should return empty string
          dictionaryDisplayEntries (emptyDictionary :: Dictionary Int String) === "",
          -- Single-entry dictionary case: Should return the single key-value pair
          case kvs of
            [] -> property True  -- No single item to test
            [(key, value)] -> dictionaryDisplayEntries (dictionaryInsert key value emptyDictionary) === "Key: " ++ show key ++ " Item: " ++ value ++ "\n",
          -- Multiple-entry dictionary case: Should return key-value pairs in sorted order
          dictionaryDisplayEntries dict === expectedOutput
        ]
