import           Control.Arrow ((>>>))
import           Data.Function ((&))
import           Data.List     (find)

main :: IO ()
main = getLine >>= (read >>> solve >>> print)

solve :: Int -> Int
solve 1 = 0
solve u = fromIntegral u
    & sqrt
    & ceiling
    & enumFromTo 2
    & map (quotRem u)
    & find (snd >>> (==0))
    & maybe 1 (\(q,_) -> q + solve q)
