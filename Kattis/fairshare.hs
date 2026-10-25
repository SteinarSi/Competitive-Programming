import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.List             (findIndex)
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    xs <- C.getContents <&> (C.lines >>> drop 1 >>> map (C.words >>> map readInt))

    let cash = sum (map head xs)
        bill = sum (map last xs)

    putStrLn (maybe "impossible" (succ >>> show) (findIndex (\[a,b] -> bill - (cash - a) <= b) xs))

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
