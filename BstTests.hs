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

bstLookupTests :: Test
bstLookupTests = TestList [
    
    ]