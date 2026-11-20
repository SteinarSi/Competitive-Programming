import           Control.Arrow ((>>>))

main :: IO ()
main = getContents >>= (
            lines
        >>> drop 1
        >>> map (words >>> map read)
        >>> solve
        >>> unlines
        >>> putStr
    )

solve :: [[Double]] -> [String]
solve [] = []
solve ([s,a]:[pd,sd]:[pb,sb]:xs)
    | pb - s * sb * cos a < pd - sd * s = "YES" : solve xs
    | otherwise = "NO" : solve xs
