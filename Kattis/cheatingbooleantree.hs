{-# LANGUAGE OverloadedStrings #-}

import           Control.Arrow         ((>>>))
import           Control.Monad         (guard)
import           Data.Array            (Array, listArray, (!))
import           Data.Bool             (bool)
import qualified Data.ByteString.Char8 as C
import qualified Data.Map.Strict       as M
import           Text.Printf           (printf)

data Type = And | Or
    deriving Eq

data Tree = Leaf Bool
          | Node Type Bool Tree Tree

main :: IO ()
main = C.getContents >>= (
            C.lines
        >>> drop 1
        >>> parse
        >>> zipWith (\i -> solve >>> printf "Case #%d: %s" i) [(1::Int)..]
        >>> unlines
        >>> putStr
    )

solve :: (Tree,Bool) -> String
solve (tree,target) = maybe "IMPOSSIBLE" show (cheats tree M.!? target)

cheats :: Tree -> M.Map Bool Int
cheats (Leaf b)    = M.singleton b 0
cheats (Node t s l r) = M.fromListWith min $ do
    (lv,lc) <- M.toList (cheats l)
    (rv,rc) <- M.toList (cheats r)
    (op,f) <- [(Or,(||)),(And,(&&))]
    guard (op == t || s)
    let oc = bool 1 0 (op == t)
    pure (f lv rv, (lc+rc+oc))

parse :: [C.ByteString] -> [(Tree,Bool)]
parse [] = []
parse (mv:xs) = (tree ! 1, v==" 1") : parse zs
  where
    Just (m,v) = C.readInt mv
    (ints,rest) = splitAt ((m-1) `div` 2) xs
    (vals,zs) = splitAt ((m+1) `div` 2) rest
    tree :: Array Int Tree
    tree = listArray (1,m) (
                zipWith (\i -> C.words >>> \[g,c] -> Node (bool Or And (g=="1")) (c=="1") (tree ! (i*2)) (tree ! (i*2+1))) [1..] ints
            <> map (("1"==) >>> Leaf) vals
        )
