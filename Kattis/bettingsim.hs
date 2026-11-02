import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.List             (elemIndex)
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    nsbm:[outcomes]:strats <- C.getContents <&> (C.lines >>> map C.words)

    let [n,s,b,m] = map readInt nsbm

        simulate :: [(Bool,Int)] -> Int
        simulate = foldl' (\c (b,s) -> if c-s < m then c else if b then c+s else c-s) b

        results = map (parse (C.unpack outcomes) >>> simulate) strats
        best = maximum results
        Just i = elemIndex best results

    putStrLn (show (i+1) <> " " <> show best)

parse :: [Char] -> [C.ByteString] -> [(Bool,Int)]
parse [] []           = []
parse (o:os) (g:s:xs) = (C.head g == o, readInt s) : parse os xs

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
