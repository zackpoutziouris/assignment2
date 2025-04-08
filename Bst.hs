module Bst where

data BST a b = Leaf -- End of the tree
             | InternalNode a b (BST a b) (BST a b) -- Any key (a) and any item (b). 2 pointers to the left and right BST sub trees

-- Eq and Show instances for comparing 2 BST objects and using show on a BST object for
-- remove entry test case to compile.
instance (Eq a, Eq b) => Eq (BST a b) where
    Leaf == Leaf = True
    (InternalNode key1 item1 leftTree1 rightTree1) == (InternalNode key2 item2 leftTree2 rightTree2) =
        key1 == key2 && item1 == item2 && leftTree1 == leftTree2 && rightTree1 == rightTree2
    _ == _ = False

instance (Show a, Show b) => Show (BST a b) where
    show Leaf = "Leaf"
    show (InternalNode key value left right) =
        "InternalNode " ++ show key ++ " " ++ show value ++ " (" ++ show left ++ ") (" ++ show right ++ ")"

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

bstRemoveEntry :: (Ord a, Eq a, Eq b) => a -> BST a b -> BST a b
bstRemoveEntry _ Leaf = Leaf
bstRemoveEntry keyToRemove (InternalNode currentKey currentItem leftTree rightTree)
    | keyToRemove == currentKey && leftTree == Leaf && rightTree == Leaf = Leaf -- Return a Leaf if key matches and both children are Leaf
    | keyToRemove < currentKey = InternalNode currentKey currentItem (bstRemoveEntry keyToRemove leftTree) rightTree -- Recursively call the function on the left sub tree if the key to remove is less than the current key
    | keyToRemove > currentKey = InternalNode currentKey currentItem leftTree (bstRemoveEntry keyToRemove rightTree) -- Recursively call the function on the right sub tree if the key to remove is greater than the current key
    | otherwise = InternalNode currentKey currentItem leftTree rightTree -- stub for now



