module Bst where

data BST = Leaf {-End of the tree-}
         | InternalNode Int String BST BST {-Integer key and string item. 2 pointers to the left and right BST sub trees-}
         
{-
bstLookup :: Int -> BST -> String
bstLookup soughtKey (InternalNode currentKey currentItem leftChild rightChild)
   = if (currentKey == soughtKey)
         then currentItem
         else 
-}