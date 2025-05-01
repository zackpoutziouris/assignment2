module Dictionary (Dictionary, emptyDictionary, dictionaryLookup, dictionaryInsert, dictionaryRemove, dictionaryDisplayEntries) where

import Bst

data Dictionary k i = Dictionary (BST k i)

emptyDictionary :: Dictionary k i
emptyDictionary = Dictionary Leaf

dictionaryLookup :: Ord k => k -> Dictionary k i -> Maybe i
dictionaryLookup soughtKey (Dictionary bst) = bstLookup soughtKey bst

dictionaryInsert :: (Ord k) => k -> i -> Dictionary k i -> Dictionary k i
dictionaryInsert key value (Dictionary bst) = Dictionary (bstInsertEntry key value bst)

dictionaryRemove :: (Ord k, Eq k, Eq i) => k -> Dictionary k i -> Dictionary k i
dictionaryRemove key (Dictionary bst) = Dictionary (bstRemoveEntry key bst)

dictionaryDisplayEntries :: (Show k) => Dictionary k String -> String 
dictionaryDisplayEntries (Dictionary bst) = bstDisplayEntriesInOrderTraversal show id bst
