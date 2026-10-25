main :: IO ()
main = do
    n <- read <$> getLine
    print ((n+51) `div` 52)
