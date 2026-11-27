import           Control.Arrow         ((>>>))
import           Data.Array            (range, rangeSize)
import           Data.Bool             (bool)
import qualified Data.ByteString.Char8 as C
import           Data.Char             (isAlpha)
import           Data.Functor          ((<&>))
import qualified Data.Map.Strict       as M
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    [n,m] <- C.getLine <&> (C.words >>> map (C.readInt >>> fromJust >>> fst))
    C.getContents >>= (C.filter isAlpha
            >>> C.unpack
            >>> flip zip (map pure (range ((1,1),(n,m))))
            >>> M.fromListWith (++)
            >>> M.elems
            >>> all (\xs -> length xs == rangeSize (minimum xs, maximum xs))
            >>> bool "NO" "YES"
            >>> putStrLn
        )
