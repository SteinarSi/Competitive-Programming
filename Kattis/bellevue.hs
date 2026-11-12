import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    _:xs <- C.getContents <&> (C.lines >>> map (C.words >>> map readNum))

    let angle :: [Double] -> [Double] -> Double
        angle [x1,y1] [x2,y2] = (180/pi) * atan (abs (y1-y2) / abs (x1-x2))

        left = maximum (map (angle (last xs)) (init xs))
        right = maximum (map (angle (head xs)) (drop 1 xs))

    print (max left right)

readNum :: Num a => C.ByteString -> a
readNum = C.readInt >>> fromJust >>> fst >>> fromIntegral
