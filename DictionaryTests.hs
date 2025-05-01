module DictionaryTests where

import Test.QuickCheck
import Dictionary
import Data.List (nubBy, sortOn)
import Data.List (foldl')

-- Helper function: removes earlier duplicates, keeps last occurrence
removeDuplicatesKeepLast :: Eq k => [(k, i)] -> [(k, i)]
removeDuplicatesKeepLast = reverse . nubBy (\(k1, _) (k2, _) -> k1 == k2) . reverse

main :: IO ()
main = do
    quickCheck prop_insertLookupMultipleEntries
    quickCheck prop_insertThenRemove
    quickCheck prop_dictionaryDisplayEntries
    return ()

-- Property: All inserted key (int) item (string) pairs can be looked up correctly
prop_insertLookupMultipleEntries :: [(Int, String)] -> Property
prop_insertLookupMultipleEntries keyItems =
    let dict = foldl' (\d (k, i) -> dictionaryInsert k i d) emptyDictionary keyItems
        finalKeyItems = removeDuplicatesKeepLast keyItems
    in conjoin [ dictionaryLookup k dict === Just i | (k, i) <- finalKeyItems ]

-- Property: All inserted key (int) item (string) pairs can be removed correctly
prop_insertThenRemove :: [(Int, String)] -> Property
prop_insertThenRemove keyItems =
  case removeDuplicatesKeepLast keyItems of
    [] -> property True
    (keyToRemove, _) : rest ->
      let dict = foldl' (\d (k, i) -> dictionaryInsert k i d) emptyDictionary ( (keyToRemove, undefined) : rest)
          dictAfterRemove = dictionaryRemove keyToRemove dict
      in conjoin $
           [dictionaryLookup keyToRemove dictAfterRemove === Nothing] ++
           [dictionaryLookup k dictAfterRemove === Just i | (k, i) <- rest]

-- Property: All inserted key (int) item (string) pairs can be displayed correctly
prop_dictionaryDisplayEntries :: [(Int, String)] -> Property
prop_dictionaryDisplayEntries keyItems =
    let 
        finalKeyItems = removeDuplicatesKeepLast keyItems
        dict = foldl' (\d (k, i) -> dictionaryInsert k i d) emptyDictionary finalKeyItems
        sortedKeyItems = sortOn fst finalKeyItems
        expectedOutput = unlines [ "Key: " ++ show k ++ " Item: " ++ i | (k, i) <- sortedKeyItems ]
    in dictionaryDisplayEntries dict === expectedOutput



