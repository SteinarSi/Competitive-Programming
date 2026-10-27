import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.List             (foldl')
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    (minX,minY,maxX,maxY) <- C.getContents <&> (C.lines 
            >>> drop 1 
            >>> map (C.words >>> map readInt) 
            >>> foldl' (\(miX,miY,maX,maY) [x,y] -> (min miX x, min miY y, max maX x, max maY y)) (maxBound,maxBound,minBound,minBound))
    [(minX,minY),(maxX,minY),(maxX,maxY),(minX,maxY)]
        & map (\(x,y) -> show x <> " " <> show y)
        & ("4":)
        & unlines
        & putStr

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
