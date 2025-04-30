module Dictionary (Dictionary, emptyDictionary, dictionaryLookup) where

import Bst

data Dictionary a b = Dictionary (BST a b)

emptyDictionary :: Dictionary a b
emptyDictionary = Dictionary Leaf

dictionaryLookup :: Ord a => a -> Dictionary a b -> Maybe b
dictionaryLookup soughtKey (emptyDictionary) = Just (error "deliberate failure") -- Stub
