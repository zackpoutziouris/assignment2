module Bst where

data BST a b = Leaf -- End of the tree
             | InternalNode a b (BST a b) (BST a b) -- Any key (a) and any item (b). 2 pointers to the left and right BST sub trees



-- Eq and Show instances for comparing 2 BST objects and using show on a BST object for the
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

-- Once we convert the current key and item to a string using the functions passed 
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
    | keyToRemove < currentKey = InternalNode currentKey currentItem (bstRemoveEntry keyToRemove leftTree) rightTree
    | keyToRemove > currentKey = InternalNode currentKey currentItem leftTree (bstRemoveEntry keyToRemove rightTree)
    | otherwise = case (leftTree, rightTree) of
        (_, Leaf)    -> leftTree 
        (Leaf, _)    -> rightTree
        _ -> 
            let (minKeyInRightSubtree, minItemInRightSubtree) = findMin rightTree
                rightSubtreeWithoutMin = bstRemoveEntry minKeyInRightSubtree rightTree
            in InternalNode minKeyInRightSubtree minItemInRightSubtree leftTree rightSubtreeWithoutMin

-- Extra function used by bstRemoveEntry function to find the node with the smallest key in a BST
findMin :: BST a b -> (a, b)
findMin (InternalNode key item Leaf _) = (key, item)
findMin (InternalNode _ _ leftTree _) = findMin leftTree

bstInsertEntry :: (Ord a) => a -> b -> BST a b -> BST a b
bstInsertEntry key item Leaf = InternalNode key item Leaf Leaf
bstInsertEntry key item (InternalNode currentKey currentItem left right)
    | key == currentKey = InternalNode key item left right
    | key < currentKey  = InternalNode currentKey currentItem (bstInsertEntry key item left) right
    | key > currentKey  = InternalNode currentKey currentItem left (bstInsertEntry key item right)

bstRightRotation :: BST a b -> BST a b
bstRightRotation Leaf = Leaf
bstRightRotation (InternalNode key item Leaf Leaf) = InternalNode key item Leaf Leaf
bstRightRotation (InternalNode key item Leaf rightTree) = InternalNode key item Leaf rightTree
bstRightRotation (InternalNode key item (InternalNode leftTreeKey leftTreeItem leftTreeLeft leftTreeRight) rightTree) =
    InternalNode leftTreeKey leftTreeItem leftTreeLeft (InternalNode key item leftTreeRight rightTree)

bstLeftRotation :: BST a b -> BST a b
bstLeftRotation Leaf = Leaf
bstLeftRotation (InternalNode key item Leaf Leaf) = InternalNode key item Leaf Leaf
bstLeftRotation (InternalNode key item leftTree Leaf) = InternalNode key item leftTree Leaf
bstLeftRotation (InternalNode key item leftTree (InternalNode rightTreeKey rightTreeItem rightTreeLeft rightTreeRight)) =
    InternalNode rightTreeKey rightTreeItem (InternalNode key item leftTree rightTreeLeft) rightTreeRight

bstCountWhereFunctionIsTrue :: (b -> Bool) -> BST a b -> Int
bstCountWhereFunctionIsTrue _ Leaf = 0
bstCountWhereFunctionIsTrue predicate (InternalNode key item Leaf Leaf) = 
     if predicate item then 1 else 0
bstCountWhereFunctionIsTrue predicate (InternalNode key item leftTree rightTree) =
    let countCurrentNode = if predicate item then 1 else 0
        countLeft = bstCountWhereFunctionIsTrue predicate leftTree
        countRight = bstCountWhereFunctionIsTrue predicate rightTree
    in countCurrentNode + countLeft + countRight