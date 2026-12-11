{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module Main where

import Control.Arrow ((&&&))
import Data.Char (isAlpha)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq(..))
import qualified Data.Sequence as S

import Text.Regex.Applicative ((=~), some, psym)
import Text.Regex.Applicative.Common (decimal)

data Parameters = Parameters {seed :: String, startIdx, len :: Int} deriving Show
type Input = Parameters

type Password = Seq Char

runStep :: Int -> Password -> Password
runStep stepNum p = p <> suffix
  where suffix = S.reverse . S.take stepNum . S.drop (stepNum - 1) $ p

part1 :: Input -> String
part1 (Parameters p start len) = toList . S.take len . S.drop prefix $ finalStr
  where prefix = start - 1
        finalStr = head . dropWhile tooShort . map fst . iterate go . (,1) $ (S.fromList p)
        tooShort = (< (len + prefix)) . length
        go (seed, stepNum) = (runStep stepNum seed, stepNum + 1)

part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare = fromMaybe (error "no parse") . (=~ input)
  where input = Parameters
          <$> ("Seed: " *> some (psym isAlpha) <* "\n")
          <*> ("Password start: " *> decimal <* "\n")
          <*> ("Password length: " *> decimal <* "\n")

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
