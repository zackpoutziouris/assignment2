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

-- For bstLookupTests test case 1
emptyBST :: BST Int String
emptyBST = Leaf

-- For bstLookupTests test case 2
singleInsertBST :: BST Int String
singleInsertBST = InternalNode 1 "Mary" Leaf Leaf

-- For bstLookupTests test case 3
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

-- Test list for testing bstLookup function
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

-- Test list for testing bstDisplayEntries function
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
 
 -- Test list for testing bstRemoveEntry function
bstRemoveEntryTests :: Test
bstRemoveEntryTests = TestList [
    TestCase (assertEqual "Remove from empty BST does nothing"
        Leaf
        (bstRemoveEntry 43 emptyBST))
  ]