module Dictionary (Dictionary, emptyDictionary, dictionaryLookup, dictionaryInsert) where

import Bst

data Dictionary a b = Dictionary (BST a b)

emptyDictionary :: Dictionary a b
emptyDictionary = Dictionary Leaf

dictionaryLookup :: Ord a => a -> Dictionary a b -> Maybe b
dictionaryLookup soughtKey (Dictionary bst) = bstLookup soughtKey bst

dictionaryInsert :: (Ord a) => a -> b -> Dictionary a b -> Dictionary a b
dictionaryInsert key value (Dictionary bst) = Dictionary (bstInsertEntry key value bst)
