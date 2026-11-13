{-# LANGUAGE MultiWayIf #-}

import           Control.Arrow      ((>>>))
import           Control.Monad      (filterM, forM_)
import           Control.Monad.ST   (ST, runST)
import           Data.Array.ST      (STUArray, modifyArray, newArray, readArray,
                                     runSTArray, writeArray)
import           Data.Array.Unboxed (Array, UArray, listArray, (!))
import           Data.Bits          (clearBit, shiftL, testBit)
import           Data.Functor       ((<&>))
import qualified Data.Set           as S

main :: IO ()
main = do
    [n,m,s]:ts:xs <- getContents <&> (lines >>> map (words >>> map read))

    let
        ttk :: UArray Int Int
        ttk = listArray (0,n-1) ts

        graph :: Array Int [(Int,Int)]
        graph = runSTArray $ do
            ret <- newArray (0,n-1) []
            forM_ xs $ \[u,v,t] -> do
                modifyArray ret (u-1) ((v-1,t):)
                modifyArray ret (v-1) ((u-1,t):)
            pure ret

        jungle :: STUArray s (Int,Int,Int) Int -> S.Set (Int,Int,(Int,Int,Int)) -> ST s Int
        jungle dist queue = do
            let ((time,rem,ix@(mask,smites,monster)), queue') = S.deleteFindMin queue
            time' <- readArray dist ix
            if | rem == 0 -> pure time
               | time /= time' -> jungle dist queue'
               | otherwise -> do
                    let next | not (testBit mask monster) = map (\(v,t) -> (time+t,rem,(mask,smites,v))) (graph ! monster)
                             | smites > 0                 = [(time, rem - 1, (clearBit mask monster, smites - 1, monster)), (time + ttk ! monster, rem - 1, (clearBit mask monster, smites, monster))]
                             | otherwise                  = [(time + ttk ! monster, rem - 1, (clearBit mask monster, smites, monster))]
                    filterM (\(time'',_,jx) -> readArray dist jx >>= \time''' -> if time'' < time''' then writeArray dist jx time'' >> pure True else pure False) next
                        >>= (foldr S.insert queue' >>> jungle dist)

    print $ runST $ do
        let mask = (1 `shiftL` n) - 1
        let rng = ((0,0,0),(mask,s,n-1))
        dist <- newArray rng maxBound
        writeArray dist (mask,s,0) 0
        jungle dist (S.singleton ((0,n,(mask, s, 0))))
