main :: IO ()
main = do
    [m,d] <- map read . words <$> getLine
    print ((d+m-1) `div` m)
