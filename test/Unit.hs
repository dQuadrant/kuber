import qualified Test.ParserTest as ParserTest
import Test.Tasty
import qualified Test.TxBuilderTest as TxBuilderTest

-- | The tests that need no node.
main :: IO ()
main = defaultMain $ testGroup "Unit" [ParserTest.tests, TxBuilderTest.tests]
