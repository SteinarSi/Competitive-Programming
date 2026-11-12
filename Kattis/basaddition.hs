import           Control.Arrow ((&&&), (>>>))
import           Data.Char     (intToDigit)
import           Data.Function ((&))

main :: IO ()
main = do
    xs <- lines <$> getContents
    [2..16]
        & filter (\b -> mapM (parse b) xs & maybe False (\[x,y,z] -> x + y == z))
        & map show
        & unlines
        & putStr

parse :: Int -> String -> Maybe Int
parse b = mapM (`lookup` (take b digits)) >>> fmap (reverse >>> zipWith (*) (map (b^) [0..]) >>> sum)

digits :: [(Char, Int)]
digits = map (intToDigit &&& id) [0..9] <> zip ['A'..'F'] [10..15]
