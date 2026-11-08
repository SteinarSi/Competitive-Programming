import           Data.Array.Unboxed (UArray, assocs, inRange, listArray, (!))
import           Data.Function      ((&))

main :: IO ()
main = do
    r:c:xs <- words <$> getContents

    let rng = ((1, 1), (read r, read c))
        grid :: UArray (Int,Int) Bool
        grid = listArray rng (concatMap (map (=='*')) xs)

    assocs grid
        & filter snd
        & map fst
        & filter (\(y,x) -> not (inRange rng (y+1,x) && grid ! (y+1,x)) && not (inRange rng (y,x+1) && grid ! (y,x+1)))
        & length
        & print
