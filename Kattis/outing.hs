import           Control.Arrow      ((***), (>>>))
import           Control.Monad      (filterM, when)
import           Control.Monad.ST   (ST, runST)
import           Data.Array.ST      (STUArray, modifyArray, newArray, readArray,
                                     writeArray)
import           Data.Array.Unboxed (Array, UArray, listArray, (!))
import           Data.Functor       ((<&>))

main :: IO ()
main = do
    n:k:xs <- getContents <&> (words >>> map read)

    let graph :: UArray Int Int
        graph = listArray (1,n) xs

        sizes = runST $ do
            repr <- newArray (1,n) (-1)
            size <- newArray (1,n) 0
            deps <- newArray (1,n) 0
            mapM_ (\u -> readArray repr u >>= \r -> when (r == -1) (search repr size deps [] u)) [1..n]
            filterM (\u -> readArray repr u <&> (==u)) [1..n]
                >>= mapM (\u -> (,) <$> readArray size u <*> readArray deps u)

        search :: STUArray s Int Int ->  STUArray s Int Int -> STUArray s Int Int -> [Int] -> Int -> ST s ()
        search repr size deps curr x = do
            r <- readArray repr x
            case r of
                -1 -> writeArray repr x (-2) >> search repr size deps (x:curr) (graph ! x)
                -2 -> do
                    let (cycle,_:dep) = span (/=x) curr
                    mapM_ (flip (writeArray repr) x) (x:curr)
                    writeArray size x (length cycle + 1)
                    writeArray deps x (length dep)
                _  -> mapM_ (flip (writeArray repr) r) curr >> modifyArray deps r (length curr +)

        m = length sizes

        dp :: Array (Int,Int) (Int,Int)
        dp = listArray ((1,0),(m,k)) $ do
            (i,(s,d)) <- zip [1..m] sizes
            curr <- [0..k]
            let skip | i == m = (0,0)
                     | otherwise = dp ! (i+1,curr)
                pick | s+curr > k = skip
                     | i == m = (s,d)
                     | otherwise = ((s+) *** (d+)) (dp ! (i+1,curr+s))
            pure $ if potential skip > potential pick
                then skip
                else pick

        potential :: (Int,Int) -> Int
        potential (s,d) = min (s+d) k

    print (potential (dp ! (1,0)))
