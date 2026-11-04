import           Control.Arrow         ((>>>))
import           Control.Monad         (filterM, forM_)
import           Control.Monad.ST      (ST)
import           Data.Array.Base       (newArray, unsafeRead, unsafeWrite)
import           Data.Array.ST         (STUArray, runSTArray, runSTUArray)
import           Data.Array.Unboxed    (Array, (!))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)
import qualified Data.Set              as S

main :: IO ()
main = do
    [b,n]:rest <- C.getContents <&> (C.lines >>> map (C.words >>> map readInt))

    let (bs,_:edges) = splitAt b rest
        graph = runSTArray $ do
            ret <- newArray (0,n) []
            forM_ edges $ \[x,y,w] -> do
                unsafeRead ret x >>= (((y,w):) >>> unsafeWrite ret x)
                unsafeRead ret y >>= (((x,w):) >>> unsafeWrite ret y)
            pure ret
        speeds = runSTUArray $ do
            ret <- newArray (0,n) 9999999999
            unsafeWrite ret 0 0
            dijkstra graph ret (S.singleton (0,0))
            pure ret

    map (\[u,f] -> fromIntegral f * speeds ! u) bs
        & sum
        & ceiling
        & print

dijkstra :: Array Int [(Int, Int)] -> STUArray s Int Double -> S.Set (Double,Int) -> ST s ()
dijkstra graph dist queue = case S.minView queue of
    Nothing -> pure ()
    Just ((du,u),queue') -> graph ! u
        & map (\(v,w) -> (du + 1 / fromIntegral w, v))
        & filterM (\(dv,v) -> unsafeRead dist v >>= \d -> if dv < d then unsafeWrite dist v dv >> pure True else pure False)
        >>= (foldr S.insert queue' >>> dijkstra graph dist)

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
