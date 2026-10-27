import           Control.Arrow         ((&&&), (>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    (n,xs) <- C.getContents <&> (C.lines >>> (head >>> readInt) &&& (drop 1 >>> map (C.words >>> map readDouble)))

    let points = zipWith (\[x1,y1,t1] [x2,y2,t2] -> (sqrt ((x1-x2)^2 + (y1-y2)^2), t2-t1)) ([0,0,0]:xs) xs

        l = solve 9999999999 (0,0) points points
        r = solve 9999999999 (0,0) (reverse points) (reverse points)

    print (min l r)

solve :: Double -> (Double,Double) -> [(Double,Double)] -> [(Double,Double)] -> Double
solve best _ _ []                                  = best
solve best _ [] _ = best
solve best (dist,time) ((d1,t1):ps1) ((d2,t2):ps2) = case compare (dist+d2) 100 of
        LT -> solve best (dist+d2,time+t2) ((d1,t1):ps1) ps2
        EQ -> solve (min best (time+t2)) (dist-d1+d2,time-t1+t2) ps1 ps2
        GT -> solve (min best time') (dist-d1,time-t1) ps1 ((d2,t2):ps2)
  where
    overflow = dist+d2-100
    time' = time+t2 - t2 * (overflow / d2)
    dist' = dist+d2 - d2 * (overflow / d2)

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst

readDouble :: C.ByteString -> Double
readDouble s
    | C.head s == '-' = negate (readDouble (C.tail s))
    | C.length r1 <= 1 = fromIntegral int
    | otherwise = fromIntegral int + float
  where
    (int, r1)
        | C.head s == '.' = (0, s)
        | otherwise = fromJust (C.readInt s)
    Just (dec, r2) = C.readInt (C.tail r1)
    float
        | C.length r1 <= 1 = 0
        | otherwise = fromIntegral dec / (10^^fromIntegral (C.length r1 - C.length r2 - 1))
