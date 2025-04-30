module Dictionary (Dictionary, emptyDictionary, dictionaryLookup, dictionaryInsert) where

import Bst

data Dictionary a b = Dictionary (BST a b)

emptyDictionary :: Dictionary a b
emptyDictionary = Dictionary Leaf

dictionaryLookup :: Ord a => a -> Dictionary a b -> Maybe b
dictionaryLookup _ _ = Nothing  -- Placeholder return value (Nothing)

dictionaryInsert :: (Ord a) => a -> b -> Dictionary a b -> Dictionary a b
dictionaryInsert _ _ dict = dict  -- Placeholder, just returns the original dictionary
