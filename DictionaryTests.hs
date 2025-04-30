module DictionaryTests where

import Test.QuickCheck
import Dictionary

main :: IO ()
main = do
    quickCheck prop_insertLookup
    return ()

-- Property to test that dictionaryLookup returns the correct value after a single insertion
prop_insertLookup :: Int -> String -> Property
prop_insertLookup key value = 
    -- Insert the key-value pair into an empty dictionary
    let dict = dictionaryInsert key value emptyDictionary
    in dictionaryLookup key dict === Just value
