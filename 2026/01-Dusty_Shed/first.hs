-- requires cabal install --lib megaparsec parser-combinators heap vector
module Main (main) where

import           Control.Monad        (void, when)
import qualified Data.List            as L
import Data.Map (Map)
import qualified Data.Map             as M
import Data.Ord (Down (..))
import           Data.Void            (Void)
import           Text.Megaparsec
import           Text.Megaparsec.Char

import Debug.Trace

exampleExpectedOutput :: ID
exampleExpectedOutput = ID 186276

newtype ID = ID Int deriving (Eq, Num, Ord, Show)
type Input = [ID]
type Parser = Parsec Void String

parseID :: Parser ID
parseID = ID . read <$> some digitChar <* optional hspace

parseInput' :: Parser Input
parseInput' = some (parseID <* eol) <* eof

parseInput :: String -> IO Input
parseInput filename = do
  input <- readFile filename
  case runParser parseInput' filename input of
    Left bundle  -> error $ errorBundlePretty bundle
    Right input' -> return input'

type Inventory = Map ID Int

compute :: Input -> ID
compute input = product . map fst . take 3 . L.sortOn (Down . snd) $ M.toList inventory
  where
    inventory = L.foldl' inventoryOne M.empty input
    inventoryOne :: Inventory -> ID -> Inventory
    inventoryOne acc i = M.insertWith (+) i 1 acc

main :: IO ()
main = do
  example <- parseInput "example"
  let exampleOutput = compute example
  when  (exampleOutput /= exampleExpectedOutput)  (error $ "example failed: got " ++ show exampleOutput ++ " instead of " ++ show exampleExpectedOutput)
  input <- parseInput "input"
  print $ compute input
