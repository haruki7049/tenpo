-- | Text, drawn with a 'Font'.
--
-- The origin of a text is the left end of its baseline, and y points up, so
-- the letters stand on the origin and descenders go below it. Control
-- characters have no glyph and take no room.
module Tenpo.ECS.GL.Text
  ( Text (..),
    PlacedGlyph (..),
    layoutText,
    textAdvance,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Data.Char (isControl)
import Tenpo.ECS.Component (Component)
import Tenpo.ECS.GL.Font (Font, GlyphInfo (GlyphInfo, glyphAdvance, glyphBearingX, glyphBearingY, glyphHeight, glyphWidth))

-- | Text component. Give the entity a 'Tenpo.ECS.GL.Material.Material' too.
data Text = Text
  { textFont :: Font,
    textContent :: String
  }

instance (MonadIO m) => Component m Text

-- | A glyph with the lower left corner of its bitmap, relative to the origin of
-- the text, in pixels.
data PlacedGlyph = PlacedGlyph
  { placedX :: !Float,
    placedY :: !Float,
    placedGlyph :: !GlyphInfo
  }
  deriving (Eq, Show)

-- | Place the glyphs of a string one after the other. Glyphs without pixels
-- (a space) are left out, but still move the pen.
layoutText :: (Char -> GlyphInfo) -> String -> [PlacedGlyph]
layoutText glyphOf = go 0 . filter (not . isControl)
  where
    go _ [] = []
    go pen (c : cs) =
      let g@GlyphInfo {glyphBearingX = bx, glyphBearingY = by, glyphWidth = w, glyphHeight = h} = glyphOf c
          placed = PlacedGlyph (pen + fromIntegral bx) (fromIntegral (by - h)) g
          rest = go (pen + glyphAdvance g) cs
       in if w > 0 && h > 0 then placed : rest else rest

-- | The width of a string: where the pen ends up.
textAdvance :: (Char -> GlyphInfo) -> String -> Float
textAdvance glyphOf = sum . map (glyphAdvance . glyphOf) . filter (not . isControl)
