import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.List             (sortOn)
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    _:m:k:xs <- C.getContents <&> (C.words >>> map readInt)
    print (100 * fromIntegral (sum (take (m+k) (sortOn negate xs))) / fromIntegral (sum xs))

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
