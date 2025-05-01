module Dictionary (Dictionary, emptyDictionary, dictionaryLookup, dictionaryInsert, dictionaryRemove, dictionaryDisplayEntries) where

import Bst

data Dictionary a b = Dictionary (BST a b)

emptyDictionary :: Dictionary a b
emptyDictionary = Dictionary Leaf

dictionaryLookup :: Ord a => a -> Dictionary a b -> Maybe b
dictionaryLookup soughtKey (Dictionary bst) = bstLookup soughtKey bst

dictionaryInsert :: (Ord a) => a -> b -> Dictionary a b -> Dictionary a b
dictionaryInsert key value (Dictionary bst) = Dictionary (bstInsertEntry key value bst)

dictionaryRemove :: (Ord a, Eq a, Eq b) => a -> Dictionary a b -> Dictionary a b
dictionaryRemove key (Dictionary bst) = Dictionary (bstRemoveEntry key bst)

dictionaryDisplayEntries :: (Show a) => Dictionary a String -> String 
dictionaryDisplayEntries (Dictionary bst) = bstDisplayEntriesInOrderTraversal show id bst
