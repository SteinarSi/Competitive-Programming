import           Control.Arrow         ((&&&), (>>>))
import           Data.Bool             (bool)
import qualified Data.ByteString.Char8 as C
import           Data.Function         (on)
import           Data.List             (maximumBy, nub)
import qualified Data.Map.Strict       as M

main :: IO ()
main = C.getContents >>= (
            C.lines
        >>> drop 1
        >>> concatMap (C.words >>> analyze)
        >>> M.fromListWith (zipWith (+))
        >>> M.toList
        >>> best
        >>> C.putStrLn
    )

best :: [(C.ByteString, [Int])] -> C.ByteString
best xs
    | any (\(y,c) -> x /= y && b == c) xs = C.pack "tie"
    | otherwise = x
  where
    (x,b) = maximumBy (compare `on` ((snd >>> sum) &&& snd)) xs

analyze :: [C.ByteString] -> [(C.ByteString, [Int])]
analyze xs = map (\x -> (x, map ((==x) >>> bool 0 1) xs)) (nub xs)
