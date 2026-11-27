import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.List             (sortOn)
import           Data.Maybe            (fromJust)

main :: IO ()
main = C.getContents >>= (
            C.lines
        >>> drop 1
        >>> map (C.words >>> map readInt)
        >>> sortOn last
        >>> solve 0
        >>> maximum
        >>> print
    )

solve :: Int -> [[Int]] -> [Int]
solve _ []         = []
solve t ([p,d]:xs) = t + p - d : solve (t+p) xs

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
