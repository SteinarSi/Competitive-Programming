import           Control.Arrow ((>>>))
import           Data.Functor  ((<&>))

main :: IO ()
main = do
    [s,r] <- getLine <&> (words >>> map (read >>> (`mod` 10)))
    print $ min (pointsUntil (r /= 7) s 6 + pointsUntil False r 7) (pointsUntil True r 6 + pointsUntil False s 7)

pointsUntil :: Bool -> Int -> Int -> Int
pointsUntil b s t = case (compare s t, b) of
    (LT,_)     -> t-s
    (EQ,True)  -> 10
    (EQ,False) -> 0
    (GT,_)     -> 10+t-s
