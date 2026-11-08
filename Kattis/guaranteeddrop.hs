import           Control.Arrow ((>>>))

main :: IO ()
main = getContents >>= (
            lines
        >>> drop 1
        >>> map (words >>> map read >>> \[p,r,g] -> solve p r g)
        >>> minimum
        >>> print
    )

solve :: Double -> Double -> Double -> Double
solve p r 0 = 0
solve p r g = p + (1-r) * solve p r (g-1)
