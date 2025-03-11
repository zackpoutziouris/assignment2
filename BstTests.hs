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

emptyBST :: BST
emptyBST = Leaf

singleInsertLookupBST :: BST
singleInsertLookupBST = InternalNode 1 "Mary" Leaf Leaf

bstLookupTests :: Test
bstLookupTests = TestList [
    TestCase (assertEqual "Lookup in empty BST" 
        "Not Found" 
        (bstLookup 42 emptyBST)),
    TestCase (assertEqual "Lookup in BST with a single item inserted" 
        "Mary" 
        (bstLookup 1 singleInsertLookupBST))
    ]
    