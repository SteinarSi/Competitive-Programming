{-# LANGUAGE OverloadedStrings #-}

import           Control.Monad           (replicateM_)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8   as C
import           System.IO               (BufferMode (..), hFlush,
                                          hSetBuffering, stdout)

main :: IO ()
main = do
    hSetBuffering stdout (BlockBuffering Nothing)
    solve
    B.hPutBuilder stdout "!\n" >> hFlush stdout

solve :: IO Int
solve = do
    l <- send "<\n" 1
    p1 <- if l == "1" then solve else return 0
    r <- send (mconcat (replicate p1 "^\n") <> "p\n>\n") (p1 + 2)
    p2 <- if r == "1" then solve else return 0
    return (p2 + 1)

send :: B.Builder -> Int -> IO C.ByteString
send b n = do
    B.hPutBuilder stdout b
    hFlush stdout
    replicateM_ (n - 1) C.getLine
    C.getLine
