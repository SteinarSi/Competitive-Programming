import           Control.Arrow         (second, (>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.List             (sort)
import           Data.Maybe            (fromJust)
import qualified Data.Set              as S

main :: IO ()
main = C.getContents >>= (
            C.lines
        >>> drop 1
        >>> map (C.words >>> map readInt)
        >>> parse
        >>> map normalize
        >>> S.fromList
        >>> S.size
        >>> print
    )

normalize :: [[Int]] -> [Int]
normalize xs = sort (map (\[x,y] -> 2001 * (y-minY) + (x-minX)) xs)
  where
    (minX,minY) = foldl' (\(!mx,!my) [x,y] -> (min mx x, min my y)) (maxBound,maxBound) xs

parse :: [[Int]] -> [[[Int]]]
parse [] = []
parse ([n]:xs) = splitAt n xs
    & second parse
    & uncurry (:)

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
