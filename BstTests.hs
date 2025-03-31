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
    bstDisplayEntriesTests
  ]

-- For bstLookupTests test case 1
emptyBST :: BST Int String
emptyBST = Leaf

-- For bstLookupTests test case 2
singleInsertLookupBST :: BST Int String
singleInsertLookupBST = InternalNode 1 "Mary" Leaf Leaf

-- For bstLookupTests test case 3
multipleInsertLookupBST :: BST Int String
multipleInsertLookupBST =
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
        (bstLookup 1 singleInsertLookupBST)),
    TestCase (assertEqual "Lookup multiple keys in multipleInsertLookupBST" 
        [Just "Mary", Just "Tom", Just "Ben", Just "Hal", Just "Stan", Just "Eve", Just "Jon"]
        (map (`bstLookup` multipleInsertLookupBST) [1, 2, 3, 4, 5, 6, 7]))
    ]

-- Test list for testing bstDisplayEntries function
bstDisplayEntriesTests :: Test
bstDisplayEntriesTests = TestList [
    TestCase (assertEqual "Display entries in an empty BST" 
        "Empty search tree" 
        (bstDisplayEntries emptyBST)),
    TestCase (assertEqual "Display entries in a BST with a single item inserted" 
        "Key: 1 Item: Mary" 
        (bstDisplayEntries singleInsertLookupBST))
    ]
 