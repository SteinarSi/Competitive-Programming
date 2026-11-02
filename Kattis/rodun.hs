{-# LANGUAGE OverloadedStrings #-}

import           Control.Arrow         ((&&&), (***), (>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.List             (partition)
import qualified Data.Map.Strict       as M

main :: IO ()
main = do
    _:names:rest <- C.getContents <&> (C.lines >>> map C.words)

    let (indeg,graph) = map (\[x,v,y] -> if v == "<" then (x,[y]) else (y,[x])) rest
            & foldr (\(_,[y]) -> M.insertWith (+) y 1) (M.fromList (map (,0) names)) &&& M.fromListWith (<>)

    M.assocs indeg
        & filter (snd >>> (==0))
        & map fst
        & order graph (length names) indeg
        & maybe "veit ekki" C.unwords
        & C.putStrLn

order :: M.Map C.ByteString [C.ByteString] -> Int -> M.Map C.ByteString Int -> [C.ByteString] -> Maybe [C.ByteString]
order _ 0 _ [] = pure []
order graph n indeg [] = Nothing
order graph n indeg (_:_:_) = Nothing
order graph n indeg [x] = M.findWithDefault [] x graph
    & map (\y -> (y, indeg M.! y))
    & partition (snd >>> (>1))
    & (foldr (\(y,c) -> M.insert y (c-1)) indeg) *** map fst
    & uncurry (order graph (n-1))
    <&> (x:)
