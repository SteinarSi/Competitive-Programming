import           Control.Arrow    ((>>>))
import           Control.Monad    (filterM, forM_)
import           Control.Monad.ST (ST, runST)
import           Data.Array.Base  (STUArray, newListArray, readArray,
                                   writeArray, (!))
import           Data.Array.ST    (modifyArray, newArray, range, runSTArray)
import           Data.Bits        (setBit, testBit)
import           Data.Char        (digitToInt)
import           Data.Function    ((&))
import           Data.Functor     ((<&>))

main :: IO ()
main = do
    n':rest <- getContents <&> lines

    let n = read n'
        (grid,_:cons) = splitAt n rest
        rng = ((1,1),(n,n))
        constraints = runSTArray $ do
            ret <- newArray rng []
            forM_ cons (words >>> \[y,x,d] -> do
                let u@(uy,ux) = (read y, read x)
                    v = case d of
                        "R" -> (uy,ux+1)
                        "L" -> (uy,ux-1)
                        "U" -> (uy-1,ux)
                        "D" -> (uy+1,ux)
                modifyArray ret u ((v,LT):)
                modifyArray ret v ((u,GT):))
            pure ret

        solve :: Int -> Int -> STUArray s (Int,Int) Int -> [(Int,Int)] -> ST s Int
        solve rows cols curr [] = pure 1
        solve rows cols curr (u@(y,x):xs) = do
            cur <- readArray curr u
            [1..n]
                & filter (\k -> cur == 0 || k == cur)
                & filter (\k -> not (testBit rows (n*y+k)) && not (testBit cols (n*x+k)))
                & filterM (\k -> constraints ! u
                    & mapM (\(v,cmp) -> readArray curr v <&> \k' -> k' == 0 || compare k k' == cmp)
                    <&> and)
                >>= mapM (\k -> do
                    writeArray curr u k
                    r <- solve (setBit rows (n*y+k)) (setBit cols (n*x+k)) curr xs
                    writeArray curr u cur
                    pure r)
                <&> sum

    print $ runST $ do
        curr <- newListArray rng (concatMap (map (\x -> if x == '.' then 0 else digitToInt x)) grid)
        solve 0 0 curr (range rng)
