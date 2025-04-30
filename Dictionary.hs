module Dictionary (Dictionary, emptyDictionary) where

import Bst

data Dictionary a b = Dictionary (BST a b)

emptyDictionary :: Dictionary a b
emptyDictionary = Dictionary Leaf
