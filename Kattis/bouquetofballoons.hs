import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.List             (findIndex, sort)
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    n:d:m:xs <- C.getContents <&> (C.words >>> map readInt)
    sort xs
        & scanl (\(v,t) x -> (v+d-t, t+x)) (0,0)
        & findIndex (fst >>> (>=m*d))
        & maybe "-1" show
        & putStrLn

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
