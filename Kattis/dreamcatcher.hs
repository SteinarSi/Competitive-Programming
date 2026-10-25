import           Control.Arrow ((>>>))
import           Data.List     (find)

main :: IO ()
main = do
    n <- read <$> getLine
    let Just k = find (gcd n >>> (==1)) [n `div` 2, n `div` 2 - 1..]
    print k
