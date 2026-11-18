import           Data.Ratio ((%))

main :: IO ()
main = getLine >>= print . solve . (% 1) . read

solve :: Rational -> Int
solve n
    | n > 2 = 1 + solve (n / 2)
    | n > 1 = 2
    | otherwise = 1
