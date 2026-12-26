module AOC.Y2025.Day1 where

import AOC.Y2021.Day24 (integer)
import Data.Either
import Data.Functor ((<&>))
import Data.Map.Strict as MS
import Data.Maybe
import Library

data Dials = Dials
  { direction :: Char,
    steps :: Int
  }
  deriving (Show)

toRot :: Dials -> CList Int -> CList Int
toRot (Dials {..})
  | direction == 'R' = Library.rotNR steps
  | otherwise = Library.rotNL steps

a :: Dials -> CList Int -> ([Maybe Int], CList Int)
a Dials {..} stCl =
  Prelude.foldl
    (\(i, cl) a -> let nl = toRot a cl in (focus cl : i, nl))
    ([], stCl)
    [Dials direction 1 | x <- [1 .. steps]]

main_pt2 :: IO Int
main_pt2 = do
  p2 <-
    Prelude.foldl
      (\(l, acc) dial -> let x = a dial acc in (fst x : l, snd x))
      ([], startCircularList)
      <$> getDials
  return $ length $ (fromJust <$> sort (concat $ fst p2)) ^.. folded . filtered (== 0)

main_pt1 :: IO (Integer, CList Int)
main_pt1 = do
  getDials
    <&> Prelude.foldl
      ( \(i, cl) a ->
          let nl = toRot a cl
              c (Just 0) i = i + 1
              c _ i = i
           in (c (focus cl) i, nl)
      )
      (0, startCircularList)

startCircularList :: CList Int
startCircularList =
  Library.rotNR 50 $
    Library.fromList
      [0 .. 99]

getDials :: IO [Dials]
getDials = do
  (Right plans) <-
    (lines <$> readFileY 2025 "d1.input")
      <&> mapM (parse dialParser "")
  return plans
  where
    dialParser =
      Dials
        <$> upper
        <*> (fromIntegral <$> integer)