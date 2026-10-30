main :: IO ()
main = do
    [a,b] <- map read . words <$> getLine
    putStrLn $ case compare (- logBase 10 (a*10**b)) 7 of
        LT -> "acid"
        EQ -> "neutral"
        GT -> "base"
