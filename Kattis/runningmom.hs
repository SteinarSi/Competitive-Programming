{-# LANGUAGE OverloadedStrings #-}

import           Control.Arrow         (first, (>>>))
import           Control.Monad.ST      (ST, runST)
import           Data.Bool             (bool)
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import qualified Data.Map.Strict       as M
import           Data.Maybe            (fromJust)
import qualified Data.Set              as S
import           Data.STRef.Strict     (STRef, modifySTRef, newSTRef, readSTRef)

main :: IO ()
main = do
    n:xs <- C.getContents <&> C.lines

    let (graph,queries) = splitAt (readInt n) xs
            & first (map (C.words >>> \[a,b] -> (a,[b])) >>> M.fromListWith (++))

        escape :: STRef s (M.Map C.ByteString Bool) -> S.Set C.ByteString -> C.ByteString -> ST s Bool
        escape safe path curr
            | S.member curr path = modifySTRef safe (M.insert curr True) >> pure True
            | otherwise = do
                s <- readSTRef safe <&> M.lookup curr
                case s of
                    Just b -> pure b
                    Nothing -> do
                        b <- mapM (escape safe (S.insert curr path)) (M.findWithDefault [] curr graph) <&> or
                        modifySTRef safe (M.insert curr b)
                        pure b

        safes = runST $ do
            ret <- newSTRef M.empty
            mapM_ (escape ret S.empty) (M.keys graph)
            readSTRef ret

    queries
        & map (\q -> q <> bool " trapped" " safe" (M.findWithDefault False q safes))
        & C.unlines
        & C.putStr

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
