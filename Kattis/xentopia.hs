{-# LANGUAGE MultiWayIf #-}

import           Control.Arrow         ((>>>))
import           Control.Monad         (filterM, forM_)
import           Control.Monad.ST      (ST, runST)
import           Data.Array            ((!))
import           Data.Array.ST         (STUArray, modifyArray, newArray,
                                        readArray, runSTArray, writeArray)
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust, mapMaybe)
import qualified Data.Set              as S

main :: IO ()
main = do
    [n,m,k1,k2]:rest <- C.getContents <&> (C.lines >>> map (C.words >>> map readInt))

    let [s,t] = last rest
        graph = runSTArray $ do
            ret <- newArray (1,n) []
            forM_ (init rest) $ \[u,v,x,c] -> do
                modifyArray ret u ((v,x,c):)
                modifyArray ret v ((u,x,c):)
            pure ret

        dijkstra :: STUArray s (Int,Int,Int) Int -> S.Set (Int,(Int,Int,Int)) -> ST s Int
        dijkstra dist queue = case S.minView queue of
            Nothing -> pure (-1)
            Just ((du,ix@(u,c1,c2)), queue') -> do
                du' <- readArray dist ix
                if | du > du'             -> dijkstra dist queue'
                   | c1+c2 == 0 && u == t -> pure du
                   | otherwise            -> graph ! u
                        & mapMaybe (\(v,x,c) -> case c of
                            0          -> Just (du+x,(v,c1,c2))
                            1 | c1 > 0 -> Just (du+x,(v,c1-1,c2))
                            2 | c2 > 0 -> Just (du+x,(v,c1,c2-1))
                            _          -> Nothing)
                        & filterM (\(dv,jx) -> readArray dist jx >>= \dv' -> if dv < dv' then writeArray dist jx dv >> pure True else pure False)
                        >>= (foldr S.insert queue' >>> dijkstra dist)
    print $ runST $ do
        dist <- newArray ((1,0,0),(n,k1,k2)) maxBound
        writeArray dist (s,k1,k2) 0
        dijkstra dist (S.singleton (0,(s,k1,k2)))

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
