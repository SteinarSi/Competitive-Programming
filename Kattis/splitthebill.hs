main :: IO ()
main = do
    n:_:xs <- map read . words <$> getContents
    print $ if sum xs `mod` n == 0
        then 1
        else 0
