import           Control.Arrow ((>>>))
import           Data.Function ((&))

main :: IO ()
main = do
    n <- read <$> getLine
    [1..]
        & takeWhile ((^9) >>> (<=n))
        & filter ((^9) >>> mod n >>> (==0))
        & last
        & print
