main :: IO ()
main = do
    xs <- getLine
    print $ if "ICPC" == map head (words xs)
        then 1
        else 0
