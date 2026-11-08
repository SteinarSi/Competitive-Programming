import           Control.Arrow ((>>>))

main :: IO ()
main = getContents >>= (
            lines
        >>> drop 1
        >>> map (words >>> map read >>> foldl1 subtract)
        >>> foldl (\(d,r) x -> if d-x < 0 then (0,r+x-d) else (d-x,r)) (0,0)
        >>> snd
        >>> print
    )
