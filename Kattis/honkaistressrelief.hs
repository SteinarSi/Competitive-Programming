import           Control.Arrow ((>>>))
import           Data.Function ((&))
import           Data.Functor  ((<&>))

main :: IO ()
main = do
    [n,a,b]:xs <- getContents <&> (lines >>> map (words >>> map read))
    xs
        & map (\[s,e] -> max 0 (((min b e) - (max a s)) / (b-a)))
        & product
        & (1-)
        & print
