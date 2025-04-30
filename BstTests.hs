module BstTests where

import Test.HUnit
import Bst

main :: IO ()
main = do
    runTestTT allTests
    return ()

allTests :: Test
allTests = TestList [
    bstLookupTests,
    bstDisplayEntriesTests,
    bstRemoveEntryTests,
    bstInsertEntryTests,
    bstRightRotationTests,
    bstLeftRotationTests,
    bstHigherOrderFunctionTests
  ]

-- BST objects defined to be used in the test cases:
emptyBST :: BST Int String
emptyBST = Leaf

singleInsertBST :: BST Int String
singleInsertBST = InternalNode 1 "Mary" Leaf Leaf

bstWithOneItemInsertedInRightTree :: BST Int String
bstWithOneItemInsertedInRightTree = 
    InternalNode 1 "Mary" 
        Leaf 
        (InternalNode 2 "Steve" Leaf Leaf)

bstWithOneItemInsertedInLeftTree :: BST Int String
bstWithOneItemInsertedInLeftTree = 
    InternalNode 1 "Mary" 
        (InternalNode 0 "Steve" Leaf Leaf)
        Leaf

bstWithCorrectRightRotationApplied :: BST Int String
bstWithCorrectRightRotationApplied =
    InternalNode 0 "Steve" 
        Leaf 
        (InternalNode 1 "Mary" Leaf Leaf)

bstWithCorrectLeftRotationApplied :: BST Int String
bstWithCorrectLeftRotationApplied = 
    InternalNode 2 "Steve"
        (InternalNode 1 "Mary" Leaf Leaf)
        Leaf

multipleInsertBST :: BST Int String
multipleInsertBST =
    InternalNode 4 "Hal"
        (InternalNode 2 "Tom"
            (InternalNode 1 "Mary" Leaf Leaf)
            (InternalNode 3 "Ben" Leaf Leaf)
        )
        (InternalNode 6 "Eve"
            (InternalNode 5 "Stan" Leaf Leaf)
            (InternalNode 7 "Jon" Leaf Leaf)
        )

removeLeftChildOfRootBST :: BST Int String
removeLeftChildOfRootBST = 
    InternalNode 31 "Anne"
        (InternalNode 7 "John" Leaf Leaf)
        Leaf

removeRightChildOfRootBST :: BST Int String
removeRightChildOfRootBST =
    InternalNode 7 "John"
        Leaf
        (InternalNode 31 "Anne" Leaf Leaf)

removeRootWithLeftChildBST :: BST Int String
removeRootWithLeftChildBST =
    InternalNode 31 "Anne"
        (InternalNode 7 "John" Leaf Leaf)
        Leaf
removeRootWithRightChildBST :: BST Int String
removeRootWithRightChildBST =
    InternalNode 7 "John"
        Leaf
        (InternalNode 31 "Anne" Leaf Leaf)

insertManyNodesBST :: BST Int String
insertManyNodesBST =
    InternalNode 22 "Mary"
        (InternalNode 0 "Harold"
            (InternalNode (-1) "Edward" Leaf Leaf) 
            (InternalNode 9 "Edward" 
                (InternalNode 4 "Steven" 
                    (InternalNode 1 "William" Leaf Leaf)
                    Leaf)
                (InternalNode 19 "Henry" Leaf Leaf)))
        (InternalNode 37 "Victoria"
            (InternalNode 26 "Charles"
                (InternalNode 24 "James"
                    (InternalNode 23 "Elizabeth" Leaf Leaf)
                    Leaf)
                (InternalNode 31 "Anne" Leaf Leaf))
            (InternalNode 42 "Elizabeth" Leaf Leaf))

removeRootWithChildrenBST :: BST Int String
removeRootWithChildrenBST =
    InternalNode 31 "Anne"
        (InternalNode 7 "John" Leaf Leaf)
        (InternalNode 42 "Elizabeth" Leaf Leaf)

bstWithAllInserted :: BST Int String
bstWithAllInserted =
    foldl (\bst (k, v) -> bstInsertEntry k v bst) emptyBST
        [ (22, "Jane")
        , (22, "Mary")
        , (0, "Harold")
        , (9, "Edward")
        , (37, "Victoria")
        , (4, "Matilda")
        , (26, "Oliver")
        , (42, "Elizabeth")
        , (19, "Henry")
        , (4, "Stephen")
        , (24, "James")
        , (-1, "Edward")
        , (31, "Anne")
        , (23, "Elizabeth")
        , (1, "William")
        , (26, "Charles")
        ]

-- My test lists for each function:
bstLookupTests :: Test
bstLookupTests = TestList [
    TestCase (assertEqual "Lookup in empty BST" 
        Nothing
        (bstLookup 42 emptyBST)),
    TestCase (assertEqual "Lookup in BST with a single item inserted" 
        (Just "Mary") 
        (bstLookup 1 singleInsertBST)),
    TestCase (assertEqual "Lookup in BST with multiple items inserted" 
        [Just "Mary", Just "Tom", Just "Ben", Just "Hal", Just "Stan", Just "Eve", Just "Jon"]
        (map (`bstLookup` multipleInsertBST) [1, 2, 3, 4, 5, 6, 7]))
    ]

bstDisplayEntriesTests :: Test
bstDisplayEntriesTests = TestList [
    TestCase (assertEqual "Display entries in an empty BST" 
        "" 
        (bstDisplayEntriesInOrderTraversal show show emptyBST)),
    TestCase (assertEqual "Display entries in a BST with a single item inserted" 
        "Key: 1 Item: Mary\n" 
        (bstDisplayEntriesInOrderTraversal show id singleInsertBST)),
    TestCase (assertEqual "Display entries in a BST with multiple items inserted" 
        "Key: 1 Item: Mary\nKey: 2 Item: Tom\nKey: 3 Item: Ben\nKey: 4 Item: Hal\nKey: 5 Item: Stan\nKey: 6 Item: Eve\nKey: 7 Item: Jon\n" 
        (bstDisplayEntriesInOrderTraversal show id multipleInsertBST))
    ]
 
bstRemoveEntryTests :: Test
bstRemoveEntryTests = TestList [
    TestCase (assertEqual "Remove from empty BST does nothing"
        Leaf
        (bstRemoveEntry 43 emptyBST)),
    TestCase $ do 
        let bstAfterRemove1 = bstRemoveEntry (6) insertManyNodesBST
        assertEqual "Check that key 6 is absent" Nothing (bstLookup (6) bstAfterRemove1)
        
        assertEqual "Check that key 22 is present" (Just "Mary") (bstLookup 22 bstAfterRemove1)
        assertEqual "Check that key 4 is present" (Just "Steven") (bstLookup 4 bstAfterRemove1)
        assertEqual "Check that key 9 is present" (Just "Edward") (bstLookup 9 bstAfterRemove1)
        assertEqual "Check that key 1 is present" (Just "William") (bstLookup 1 bstAfterRemove1)
        assertEqual "Check that key 0 is present" (Just "Harold") (bstLookup 0 bstAfterRemove1)
        assertEqual "Check that key 24 is present" (Just "James") (bstLookup 24 bstAfterRemove1)
        assertEqual "Check that key 26 is present" (Just "Charles") (bstLookup 26 bstAfterRemove1)
        assertEqual "Check that key 19 is present" (Just "Henry") (bstLookup 19 bstAfterRemove1)
        assertEqual "Check that key 31 is present" (Just "Anne") (bstLookup 31 bstAfterRemove1)
        assertEqual "Check that key 23 is present" (Just "Elizabeth") (bstLookup (23) bstAfterRemove1)
        assertEqual "Check that key 37 is present" (Just "Victoria") (bstLookup (37) bstAfterRemove1)
        assertEqual "Check that key 42 is present" (Just "Elizabeth") (bstLookup (42) bstAfterRemove1)
        assertEqual "Check that key -1 is present" (Just "Edward") (bstLookup (-1) bstAfterRemove1),
    TestCase (assertEqual "Remove childless root node"
        Leaf
        (bstRemoveEntry 1 (singleInsertBST))),
    TestCase $ do
        let bstAfterRemove = bstRemoveEntry 7 removeLeftChildOfRootBST
        assertEqual "Check that key 7 is absent" Nothing (bstLookup 7 bstAfterRemove)
        assertEqual "Check that key 31 is present" (Just "Anne") (bstLookup 31 bstAfterRemove),
    TestCase $ do
        let bstAfterRemove = bstRemoveEntry 31 removeRightChildOfRootBST
        assertEqual "Check that key 31 is absent" Nothing (bstLookup 31 bstAfterRemove)
        assertEqual "Check that key 7 is present" (Just "John") (bstLookup 7 bstAfterRemove),
    TestCase $ do 
        let bstAfterRemove1 = bstRemoveEntry (-1) insertManyNodesBST
        assertEqual "Check that key -1 is absent" Nothing (bstLookup (-1) bstAfterRemove1)
        let bstAfterRemove2 = bstRemoveEntry (1) bstAfterRemove1
        assertEqual "Check that key 1 is absent" Nothing (bstLookup (1) bstAfterRemove2)
        let bstAfterRemove3 = bstRemoveEntry (19) bstAfterRemove2
        assertEqual "Check that key 19 is absent" Nothing (bstLookup (19) bstAfterRemove3)
        let bstAfterRemove4 = bstRemoveEntry (23) bstAfterRemove3
        assertEqual "Check that key 23 is absent" Nothing (bstLookup (23) bstAfterRemove4)
        let bstAfterRemove5 = bstRemoveEntry (31) bstAfterRemove4
        assertEqual "Check that key 31 is absent" Nothing (bstLookup (31) bstAfterRemove5)
        let bstAfterRemove6 = bstRemoveEntry (42) bstAfterRemove5
        assertEqual "Check that key 42 is absent" Nothing (bstLookup (42) bstAfterRemove6)
        let bstAfterRemove7 = bstRemoveEntry (4) bstAfterRemove6
        assertEqual "Check that key 4 is absent" Nothing (bstLookup (4) bstAfterRemove7)
        
        assertEqual "Check that key 22 is present" (Just "Mary") (bstLookup 22 bstAfterRemove7)
        assertEqual "Check that key 9 is present" (Just "Edward") (bstLookup 9 bstAfterRemove7)
        assertEqual "Check that key 0 is present" (Just "Harold") (bstLookup 0 bstAfterRemove7)
        assertEqual "Check that key 24 is present" (Just "James") (bstLookup 24 bstAfterRemove7)
        assertEqual "Check that key 26 is present" (Just "Charles") (bstLookup 26 bstAfterRemove7)
        assertEqual "Check that key 37 is present" (Just "Victoria") (bstLookup 37 bstAfterRemove7),
    TestCase $ do
        let bstAfterRemove = bstRemoveEntry 31 removeRootWithLeftChildBST
        assertEqual "Check that key 31 is absent" Nothing (bstLookup 31 bstAfterRemove)
        assertEqual "Check that key 7 is present" (Just "John") (bstLookup 7 bstAfterRemove),
    TestCase $ do 
        let bstAfterRemove = bstRemoveEntry 7 removeRootWithRightChildBST
        assertEqual "Check that key 7 is absent" Nothing (bstLookup 7 bstAfterRemove)
        assertEqual "Check that key 31 is present" (Just "Anne") (bstLookup 31 bstAfterRemove),
    TestCase $ do 
        let bstAfterRemove1 = bstRemoveEntry (4) insertManyNodesBST
        assertEqual "Check that key 4 is absent" Nothing (bstLookup (4) bstAfterRemove1)
        let bstAfterRemove2 = bstRemoveEntry (1) bstAfterRemove1
        assertEqual "Check that key 1 is absent" Nothing (bstLookup (1) bstAfterRemove2)
        let bstAfterRemove3 = bstRemoveEntry (9) bstAfterRemove2
        assertEqual "Check that key 9 is absent" Nothing (bstLookup (9) bstAfterRemove3)
        
        assertEqual "Check that key 22 is present" (Just "Mary") (bstLookup 22 bstAfterRemove3)
        assertEqual "Check that key 0 is present" (Just "Harold") (bstLookup 0 bstAfterRemove3)
        assertEqual "Check that key 24 is present" (Just "James") (bstLookup 24 bstAfterRemove3)
        assertEqual "Check that key 26 is present" (Just "Charles") (bstLookup 26 bstAfterRemove3)
        assertEqual "Check that key 19 is present" (Just "Henry") (bstLookup 19 bstAfterRemove3)
        assertEqual "Check that key 31 is present" (Just "Anne") (bstLookup 31 bstAfterRemove3)
        assertEqual "Check that key 23 is present" (Just "Elizabeth") (bstLookup 23 bstAfterRemove3)
        assertEqual "Check that key 37 is present" (Just "Victoria") (bstLookup 37 bstAfterRemove3)
        assertEqual "Check that key 42 is present" (Just "Elizabeth") (bstLookup 42 bstAfterRemove3)
        assertEqual "Check that key -1 is present" (Just "Edward") (bstLookup (-1) bstAfterRemove3),
    TestCase $ do 
        let bstAfterRemove = bstRemoveEntry 31 removeRootWithChildrenBST
        assertEqual "Check that key 31 is absent" Nothing (bstLookup 31 bstAfterRemove)
        assertEqual "Check that key 7 is present" (Just "John") (bstLookup 7 bstAfterRemove)
        assertEqual "Check that key 42 is present" (Just "Elizabeth") (bstLookup 42 bstAfterRemove),
    TestCase $ do 
        let bstAfterRemove1 = bstRemoveEntry (0) insertManyNodesBST
        assertEqual "Check that key 0 is absent" Nothing (bstLookup (0) bstAfterRemove1)
        let bstAfterRemove2 = bstRemoveEntry (37) bstAfterRemove1
        assertEqual "Check that key 37 is absent" Nothing (bstLookup (37) bstAfterRemove2)
        let bstAfterRemove3 = bstRemoveEntry (22) bstAfterRemove2
        assertEqual "Check that key 22 is absent" Nothing (bstLookup (22) bstAfterRemove3)
        
        assertEqual "Check that key 4 is present" (Just "Steven") (bstLookup 4 bstAfterRemove3)
        assertEqual "Check that key 9 is present" (Just "Edward") (bstLookup 9 bstAfterRemove3)
        assertEqual "Check that key 1 is present" (Just "William") (bstLookup 1 bstAfterRemove3)
        assertEqual "Check that key 24 is present" (Just "James") (bstLookup 24 bstAfterRemove3)
        assertEqual "Check that key 26 is present" (Just "Charles") (bstLookup 26 bstAfterRemove3)
        assertEqual "Check that key 19 is present" (Just "Henry") (bstLookup 19 bstAfterRemove3)
        assertEqual "Check that key 31 is present" (Just "Anne") (bstLookup 31 bstAfterRemove3)
        assertEqual "Check that key 23 is present" (Just "Elizabeth") (bstLookup 23 bstAfterRemove3)
        assertEqual "Check that key 42 is present" (Just "Elizabeth") (bstLookup 42 bstAfterRemove3)
        assertEqual "Check that key -1 is present" (Just "Edward") (bstLookup (-1) bstAfterRemove3)
  ]

bstInsertEntryTests :: Test
bstInsertEntryTests = TestList [
    TestCase $ do
        let bstAfterInsert = bstInsertEntry 1 "Emily" emptyBST
        assertEqual "Check that key 1 is present" (Just "Emily") (bstLookup 1 bstAfterInsert),
    TestCase $ do
        let bstAfterInsert = bstInsertEntry 1 "Emily" emptyBST
        let bstAfterInsert2 = bstInsertEntry 1 "John" bstAfterInsert
        assertEqual "Check that key 1 is present with new overwritten item" (Just "John") (bstLookup 1 bstAfterInsert2),
    TestCase $ do
        assertEqual "Check that key 22 is present with new overwritten item" (Just "Mary") (bstLookup 22 bstWithAllInserted)
        assertEqual "Check that key 0 is present" (Just "Harold") (bstLookup 0 bstWithAllInserted)
        assertEqual "Check that key 9 is present" (Just "Edward") (bstLookup 9 bstWithAllInserted)
        assertEqual "Check that key 37 is present" (Just "Victoria") (bstLookup 37 bstWithAllInserted)
        assertEqual "Check that key 42 is present" (Just "Elizabeth") (bstLookup 42 bstWithAllInserted)
        assertEqual "Check that key 19 is present" (Just "Henry") (bstLookup 19 bstWithAllInserted)
        assertEqual "Check that key 4 is present with new overwritten item" (Just "Stephen") (bstLookup 4 bstWithAllInserted)
        assertEqual "Check that key 24 is present" (Just "James") (bstLookup 24 bstWithAllInserted)
        assertEqual "Check that key -1 is present" (Just "Edward") (bstLookup (-1) bstWithAllInserted)
        assertEqual "Check that key 31 is present" (Just "Anne") (bstLookup 31 bstWithAllInserted)
        assertEqual "Check that key 23 is present" (Just "Elizabeth") (bstLookup 23 bstWithAllInserted)
        assertEqual "Check that key 1 is present" (Just "William") (bstLookup 1 bstWithAllInserted)
        assertEqual "Check that key 26 is present with new overwritten item" (Just "Charles") (bstLookup 26 bstWithAllInserted)
  ]

bstRightRotationTests :: Test
bstRightRotationTests = TestList [
    TestCase $ do
        let rotatedBST = bstRightRotation emptyBST
        assertEqual "Right rotation on empty BST should return empty BST" (emptyBST) (rotatedBST),
    TestCase $ do 
        let rotatedBST = bstRightRotation singleInsertBST
        assertEqual "Right rotation on a top node with 2 leaf nodes should just return the top node" (singleInsertBST) (rotatedBST),
    TestCase $ do 
        let rotatedBST = bstRightRotation bstWithOneItemInsertedInRightTree
        assertEqual "Right rotation on a top node with 1 sub tree on the right with leaf on the left should just return the BST unchanged" (bstWithOneItemInsertedInRightTree) (rotatedBST),
    TestCase $ do 
        let rotatedBST = bstRightRotation bstWithOneItemInsertedInLeftTree
        assertEqual "Right rotation on a top node with the correct format should return the correctly rotated BST" (bstWithCorrectRightRotationApplied) (rotatedBST)
    ]

bstLeftRotationTests :: Test
bstLeftRotationTests = TestList [
    TestCase $ do
        let rotatedBST = bstLeftRotation emptyBST
        assertEqual "Left rotation on empty BST should return empty BST" (emptyBST) (rotatedBST),
    TestCase $ do 
        let rotatedBST = bstLeftRotation singleInsertBST
        assertEqual "Left rotation on a top node with 2 leaf nodes should just return the top node" (singleInsertBST) (rotatedBST),
    TestCase $ do 
        let rotatedBST = bstLeftRotation bstWithOneItemInsertedInLeftTree
        assertEqual "Left rotation on a top node with 1 sub tree on the left with leaf on the right should just return the BST unchanged" (bstWithOneItemInsertedInLeftTree) (rotatedBST),
    TestCase $ do 
        let rotatedBST = bstLeftRotation bstWithOneItemInsertedInRightTree
        assertEqual "Left rotation on a top node with the correct format should return the correctly rotated BST" (bstWithCorrectLeftRotationApplied) (rotatedBST)
    ]

bstHigherOrderFunctionTests :: Test
bstHigherOrderFunctionTests = TestList [
    TestCase $ do
        let count = bstCountWhereFunctionIsTrue (elem 'a') (emptyBST)
        assertEqual "Predicate function on an empty BST should always return 0" (0) (count),
    TestCase $ do   
        let count = bstCountWhereFunctionIsTrue (elem 'a') (singleInsertBST)
        assertEqual "Apply the predicate function on a BST with a single item inserted test" (1) (count),
    TestCase $ do   
        let count = bstCountWhereFunctionIsTrue (elem 'a') (multipleInsertBST)
        assertEqual "Apply the predicate function on a BST with multiple items inserted test" (3) (count)
    ]
