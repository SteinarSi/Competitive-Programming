import           Control.Arrow      ((>>>))
import           Data.Array.ST      (modifyArray, newArray, runSTArray)
import           Data.Array.Unboxed (Array, assocs, listArray, (!))
import           Data.Functor       ((<&>))

main :: IO ()
main = do
    [xs,ys] <- getContents <&> (lines >>> map count)
    print $ if xs /= ys
        then 0
        else foldl (\r (_,x) -> r `div` (fac ! x)) (fac ! sum (map snd xs)) xs

fac :: Array Integer Integer
fac = listArray (0,20) (1 : map (\x -> x * fac ! (x-1)) [1..20])

count :: String -> [(Char,Integer)]
count xs = assocs $ runSTArray $ do
    ret <- newArray ('a','z') 0
    mapM_ (flip (modifyArray ret) succ) xs
    pure ret
