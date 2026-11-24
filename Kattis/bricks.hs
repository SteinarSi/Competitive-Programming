import           Control.Arrow ((&&&), (***), (>>>))
import           Data.Array    (Array, listArray, range, (!))
import           Data.Bool     (bool)
import           Data.Function ((&))
import           Data.List     (dropWhileEnd, nub, transpose)

type Board = (Int,Int,Int,Int,Int,Int)
type Move = Board

main :: IO ()
main = do
    n':rest <- lines <$> getContents

    let n = read n'

        dp :: Array (Int,Board) Int
        dp = listArray ((0,(0,0,0,0,0,0)), (n-1,(2,2,2,2,2,2))) $ do
            (i,(s,moves)) <- zip [0..n-1] (parse rest)
            board <- range ((0,0,0,0,0,0), (2,2,2,2,2,2))
            moves
                & map (place board >>> \(c,board') -> s*c + bool (dp ! (i+1,board')) 0 (i+1==n))
                & maximum
                & pure

    print (dp ! (0,(0,0,0,0,0,0)))

parse :: [String] -> [(Int,[Move])]
parse []       = []
parse (whs:xs) = (s,ms) : parse zs
  where
    [w,h,s] = map read (words whs)
    (ys,zs) = splitAt h xs
    ms = map (map ((=='#') >>> bool 0 1)) ys
        & iterate (transpose >>> map reverse)
        & take 4
        & nub
        & concatMap (map sum >>> dropWhile (==0) >>> dropWhileEnd (==0) >>> moves)

    moves [a] = [(a,0,0,0,0,0),(0,a,0,0,0,0),(0,0,a,0,0,0),(0,0,0,a,0,0),(0,0,0,0,a,0),(0,0,0,0,0,a)]
    moves [a,b] = [(a,b,0,0,0,0),(0,a,b,0,0,0),(0,0,a,b,0,0),(0,0,0,a,b,0),(0,0,0,0,a,b)]
    moves [a,b,c] = [(a,b,c,0,0,0),(0,a,b,c,0,0),(0,0,a,b,c,0),(0,0,0,a,b,c)]
    moves [a,b,c,d] = [(a,b,c,d,0,0),(0,a,b,c,d,0),(0,0,a,b,c,d)]
    moves [a,b,c,d,e] = [(a,b,c,d,e,0),(0,a,b,c,d,e)]
    moves [a,b,c,d,e,f] = [(a,b,c,d,e,f)]

place :: Board -> Move -> (Int, Board)
place (a,b,c,d,e,f) (x,y,z,u,v,w) = (sa+sb+sc+sd+se+sf, (a',b',c',d',e',f'))
  where
    (a',sa) = bool (a+x,0) (0,a+x) (a+x >= 3)
    (b',sb) = bool (b+y,0) (0,b+y) (b+y >= 3)
    (c',sc) = bool (c+z,0) (0,c+z) (c+z >= 3)
    (d',sd) = bool (d+u,0) (0,d+u) (d+u >= 3)
    (e',se) = bool (e+v,0) (0,e+v) (e+v >= 3)
    (f',sf) = bool (f+w,0) (0,f+w) (f+w >= 3)
