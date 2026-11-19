import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Char             (ord)
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import qualified Data.IntMap.Strict    as M

main :: IO ()
main = C.getContents >>= (
            C.lines
        >>> drop 1
        >>> map (C.unpack >>> map ord)
        >>> foldl insert empty
        >>> space 0
        >>> print
    )

data Trie = Trie {
        ends     :: Int,
        children :: M.IntMap Trie
    }

empty :: Trie
empty = Trie {
        ends = 0,
        children = M.empty
    }

insert :: Trie -> [Int] -> Trie
insert trie []     = trie {ends = ends trie + 1}
insert Trie {ends, children} (x:xs) = Trie {
        ends     = ends + 1,
        children = M.insert x (insert (M.findWithDefault empty x children) xs) children
    }

space :: Int -> Trie -> Int
space l Trie {ends, children}
    | ends == 1 = l
    | otherwise = M.elems children
        & map (space (l+1))
        & sum
