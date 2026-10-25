import           Control.Arrow ((>>>))
import           Data.Char     (isAlpha)
import           Data.Functor  ((<&>))

main :: IO ()
main = do
    [_,ds,_,ps] <- getContents <&> (lines >>> map words)
    putStrLn $ case compare (score 0 ds) (score 0 ps) of
        LT -> "Player"
        EQ -> "Push"
        GT -> "Dealer"

score :: Int -> [String] -> Maybe Int
score s []
    | s > 21    = Nothing
    | otherwise = Just s
score s ("A":xs) = max (score (s+1) xs) (score (s+11) xs)
score s (x:xs)
    | any isAlpha x = score (s+10) xs
    | otherwise     = score (s+read x) xs
