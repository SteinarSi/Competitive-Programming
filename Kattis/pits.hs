import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    n:xs <- C.getContents <&> (C.words >>> map readInt)

    let _:left = scanl (\r x -> if x == 0 then r+1 else min (r+1) x) 0 xs
        right = scanr (\x r -> if x == 0 then r+1 else min (r+1) x) 999999999 xs

    zipWith min left right
        & map (fromIntegral >>> recip)
        & sum
        & print

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
