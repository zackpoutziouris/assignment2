module Bst where

data BST a b = Leaf -- End of the tree
             | InternalNode a b (BST a b) (BST a b) -- Any key (a) and any item (b). 2 pointers to the left and right BST sub trees

-- Once we convert the current key and item to a string using the fucntions passed 
-- to the bstDisplayEntries function, we can asign them to this DisplayEntry type as strings.
-- This allows us to define a custom show instance for this DisplayEntry type that formats 
-- the output string we expect for each node in the tree.
data DisplayEntry = DisplayEntry String String

instance Show DisplayEntry where
    show (DisplayEntry keyStr itemStr) = "Key: " ++ keyStr ++ " Item: " ++ itemStr
         
bstLookup :: (Ord a) => a -> (BST a b) -> Maybe b
bstLookup soughtKey (Leaf) = Nothing
bstLookup soughtKey (InternalNode currentKey currentItem leftTree rightTree) = 
    if soughtKey == currentKey 
        then Just currentItem
    else if soughtKey < currentKey
        then bstLookup soughtKey leftTree
    else bstLookup soughtKey rightTree

bstDisplayEntriesInOrderTraversal :: (a -> String) -> (b -> String) -> BST a b -> String
bstDisplayEntriesInOrderTraversal _ _ Leaf = ""
bstDisplayEntriesInOrderTraversal functionToConvertKey functionToConvertItem (InternalNode currentKey currentItem leftTree rightTree) =
    let convertedKey = functionToConvertKey currentKey
        convertedItem = functionToConvertItem currentItem
        entry = DisplayEntry convertedKey convertedItem
    in  bstDisplayEntriesInOrderTraversal functionToConvertKey functionToConvertItem leftTree ++
        show entry ++ "\n" ++
        bstDisplayEntriesInOrderTraversal functionToConvertKey functionToConvertItem rightTree

              


    

