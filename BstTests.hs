module BstTests where
import Test.HUnit
import Bst

main :: IO ()
main = do
    runTestTT allTests
    return ()

allTests :: Test
allTests = TestList [
    bstLookupTests
  ]

-- For bstLookupTests test case 1
emptyBST :: BST
emptyBST = Leaf

-- For bstLookupTests test case 2
singleInsertLookupBST :: BST
singleInsertLookupBST = InternalNode 1 "Mary" Leaf Leaf

-- Test list for testing bstLookup function
bstLookupTests :: Test
bstLookupTests = TestList [
    TestCase (assertEqual "Lookup in empty BST" 
        "Not Found" 
        (bstLookup 42 emptyBST)),
    TestCase (assertEqual "Lookup in BST with a single item inserted" 
        "Mary" 
        (bstLookup 1 singleInsertLookupBST))
    ]
    