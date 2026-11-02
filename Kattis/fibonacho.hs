main :: IO ()
main = do
    [a3,a4,a5] <- map read . words <$> getLine

    let a2 = a5 - a4
        a1 = a4 - a3
        a0 = a3 - a2

    putStrLn (unwords (map show [a0, a1, a2]))
