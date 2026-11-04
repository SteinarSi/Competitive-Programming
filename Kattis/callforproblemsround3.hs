import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.List             (sort)
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    n:t:xs <- C.getContents <&> (C.words >>> map readInt)
    sort xs
        & foldl (\(c,p) x -> if x-p >= t then (c+1,x) else (c,p)) (0,-t)
        & fst
        & print

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
