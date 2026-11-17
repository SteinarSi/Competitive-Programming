main :: IO ()
main = do
    [h1,d1,t1,h2,d2,t2] <- map read . words <$> getContents

    putStrLn $ case compare (ttk d1 t1 h2) (ttk d2 t2 h1) of
        LT -> "player one"
        GT -> "player two"
        EQ -> "draw"

ttk :: Int -> Int -> Int -> Int
ttk d t h
    | d >= h    = 0
    | otherwise = t + ttk d t (h-d)
