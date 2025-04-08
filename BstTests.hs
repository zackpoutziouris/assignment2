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
    bstRemoveEntryTests
  ]

-- BST objects defined to be used in the test cases:
emptyBST :: BST Int String
emptyBST = Leaf

singleInsertBST :: BST Int String
singleInsertBST = InternalNode 1 "Mary" Leaf Leaf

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
        let bstAfterRemove = bstRemoveEntry 31 removeRootWithLeftChildBST
        assertEqual "Check that key 31 is absent" Nothing (bstLookup 31 bstAfterRemove)
        assertEqual "Check that key 7 is present" (Just "John") (bstLookup 7 bstAfterRemove),
    TestCase $ do 
        let bstAfterRemove = bstRemoveEntry 7 removeRootWithRightChildBST
        assertEqual "Check that key 7 is absent" Nothing (bstLookup 7 bstAfterRemove)
        assertEqual "Check that key 31 is present" (Just "Anne") (bstLookup 31 bstAfterRemove)
  ]