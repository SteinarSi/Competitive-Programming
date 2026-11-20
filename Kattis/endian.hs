main :: IO ()
main = do
    [f,t,_,_:bx:xs] <- words <$> getContents

    putStrLn ('0' : bx : if f == t
        then xs
        else if bx == 'x'
            then swap 2 xs
            else swap 8 xs)

swap :: Int -> String -> String
swap _ "" = ""
swap c xs = let (ys,zs) = splitAt c xs in swap c zs <> ys
