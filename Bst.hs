module Bst where

data BST = Leaf -- End of the tree
         | InternalNode Int String BST BST -- Integer key and string item. 2 pointers to the left and right BST sub trees
         
bstLookup :: Int -> BST -> String
bstLookup soughtKey (Leaf) = "Not Found"
bstLookup soughtKey (InternalNode currentKey currentItem leftTree rightTree) = 
    if soughtKey == currentKey 
        then currentItem
    else if soughtKey < currentKey
        then bstLookup soughtKey leftTree
    else bstLookup soughtKey rightTree

bstDisplayEntries :: BST -> String
bstDisplayEntries (Leaf) = "Empty search tree"