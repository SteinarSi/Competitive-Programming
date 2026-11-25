main :: IO ()
main = do
    n <- getLine
    print (catalan (read n + 1))

catalan :: Integer -> Integer
catalan n = choose (2*n) n `div` (n+1)

choose :: Integer -> Integer -> Integer
choose n k
    | k > n           = 0
    | k == 0          = 1
    | k > (n `div` 2) = n `choose` (n-k)
    | otherwise       = n * ((n-1) `choose` (k-1)) `div` k
