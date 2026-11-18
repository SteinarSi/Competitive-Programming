main :: IO ()
main = do
    n <- read <$> getLine
    print (4 ^ n * 2 ^ n)
