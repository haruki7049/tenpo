-- | Packing glyph bitmaps into one atlas. Pure, so it can be tested without a
-- window.
module Tenpo.ECS.GL.Font.Atlas
  ( packShelves,
    nextPowerOfTwo,
    padding,
  )
where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | Empty pixels kept to the right of and below every bitmap, so that
-- filtering does not pick up a neighbour.
padding :: Int
padding = 1

-- | The smallest power of two that is at least the given number.
nextPowerOfTwo :: Int -> Int
nextPowerOfTwo n = go 1
  where
    go p
      | p >= n = p
      | otherwise = go (p * 2)

-- | Place bitmaps of the given sizes (width, height) in rows ("shelves") of an
-- atlas that is @width@ pixels wide, tallest first. Returns the height used and
-- the top left corner of every bitmap. Bitmaps without pixels are placed at
-- (0, 0) and take no room. Gives 'Nothing' if a bitmap is wider than the
-- atlas.
packShelves :: Int -> [(Char, (Int, Int))] -> Maybe (Int, Map Char (Int, Int))
packShelves width items
  | any (\(_, (w, _)) -> w + padding > width) real = Nothing
  | otherwise = Just (y + rowHeight, positions)
  where
    real = [item | item@(_, (w, h)) <- items, w > 0, h > 0]
    empty = Map.fromList [(c, (0, 0)) | (c, (w, h)) <- items, w <= 0 || h <= 0]
    sorted = sortOn (negate . snd . snd) real
    (_, y, rowHeight, placed) = foldl' place (0, 0, 0, Map.empty) sorted
    positions = Map.union placed empty
    place (x, row, height, acc) (c, (w, h))
      | x + w + padding > width =
          (w + padding, row + height, h + padding, Map.insert c (0, row + height) acc)
      | otherwise =
          (x + w + padding, row, max height (h + padding), Map.insert c (x, row) acc)
