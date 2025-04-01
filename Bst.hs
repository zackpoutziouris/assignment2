module Bst where

data BST a b = Leaf -- End of the tree
             | InternalNode a b (BST a b) (BST a b) -- Any key (a) and any item (b). 2 pointers to the left and right BST sub trees
         
bstLookup :: (Ord a) => a -> (BST a b) -> Maybe b
bstLookup soughtKey (Leaf) = Nothing
bstLookup soughtKey (InternalNode currentKey currentItem leftTree rightTree) = 
    if soughtKey == currentKey 
        then Just currentItem
    else if soughtKey < currentKey
        then bstLookup soughtKey leftTree
    else bstLookup soughtKey rightTree

bstDisplayEntriesPreOrderTraversal :: (a -> String) -> (b -> String) -> (BST a b) -> String
bstDisplayEntriesPreOrderTraversal _ _ Leaf = ""
bstDisplayEntriesPreOrderTraversal functionToConvertKey functionToConvertItem (InternalNode currentKey currentItem leftTree rightTree) = 
    "Key: " ++ functionToConvertKey currentKey ++ " Item: " ++ functionToConvertItem currentItem ++ " " ++
    bstDisplayEntriesPreOrderTraversal functionToConvertKey functionToConvertItem leftTree ++
    bstDisplayEntriesPreOrderTraversal functionToConvertKey functionToConvertItem rightTree              


    

