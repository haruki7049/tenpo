{-# LANGUAGE PatternSynonyms #-}

-- | Fonts for text drawing: TrueType and OpenType (including CFF outlines),
-- rasterized with FreeType into one texture.
module Tenpo.ECS.GL.Font
  ( Font,
    GlyphInfo (..),
    loadFont,
    printableAscii,
    fontGlyph,
    fontTexture,
    fontAtlasSize,
    Raster (..),
    rasterizeFont,
    composeAtlas,
  )
where

import Control.Monad (forM, forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Data.Char (ord)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Foreign.Storable (peek)
import FreeType
  ( FT_Bitmap (FT_Bitmap, bBuffer, bPitch, bPixel_mode, bRows, bWidth),
    FT_FaceRec (frGlyph),
    FT_GlyphSlotRec (gsrAdvance, gsrBitmap, gsrBitmap_left, gsrBitmap_top),
    FT_Vector (vX),
    ft_Get_Char_Index,
    ft_Load_Glyph,
    ft_Set_Pixel_Sizes,
    ft_With_FreeType,
    ft_With_Memory_Face,
    pattern FT_LOAD_RENDER,
    pattern FT_PIXEL_MODE_GRAY,
  )
import Graphics.Rendering.OpenGL qualified as GL
import Tenpo.ECS.GL.Font.Atlas (nextPowerOfTwo, packShelves)

-- | What is needed to draw one glyph, in pixels.
data GlyphInfo = GlyphInfo
  { -- | How far the pen moves after the glyph.
    glyphAdvance :: !Float,
    -- | From the pen to the left edge of the bitmap.
    glyphBearingX :: !Int,
    -- | From the baseline up to the top edge of the bitmap.
    glyphBearingY :: !Int,
    glyphWidth :: !Int,
    glyphHeight :: !Int,
    -- | The top left corner of the bitmap in the atlas.
    glyphAtlasX :: !Int,
    glyphAtlasY :: !Int
  }
  deriving (Eq, Show)

-- | A font at one pixel size, with its glyphs in a texture.
data Font = Font
  { fontTexture :: !GL.TextureObject,
    fontAtlasSize :: !(Int, Int),
    fontGlyphs :: !(Map Char GlyphInfo),
    -- | Used for characters that are not in the font or were not loaded.
    fontFallback :: !GlyphInfo
  }

-- | The glyph for a character.
fontGlyph :: Font -> Char -> GlyphInfo
fontGlyph font c = Map.findWithDefault (fontFallback font) c (fontGlyphs font)

-- | The characters from space to @~@.
printableAscii :: [Char]
printableAscii = [' ' .. '~']

-- | The width of the atlas. 2048 pixels hold well over a thousand glyphs of
-- 32 pixels.
atlasWidth :: Int
atlasWidth = 2048

-- | A glyph as FreeType drew it: its metrics (with the atlas position still at
-- (0, 0)) and its pixels, one byte per pixel, row by row from the top.
data Raster = Raster GlyphInfo B.ByteString
  deriving (Eq, Show)

-- | Draw the glyphs of the given characters, and the font's "missing glyph",
-- with FreeType at the given pixel height. A character the font has no glyph for
-- is left out, and so is a repeated one. This needs no OpenGL context. Fails with
-- an exception if FreeType cannot read the font.
rasterizeFont :: ByteString -> Int -> [Char] -> IO (Raster, [(Char, Raster)])
rasterizeFont bytes pixelHeight chars =
  BU.unsafeUseAsCStringLen bytes $ \(ptr, len) ->
    ft_With_FreeType $ \lib ->
      ft_With_Memory_Face lib (castPtr ptr) (fromIntegral len) 0 $ \face -> do
        ft_Set_Pixel_Sizes face 0 (fromIntegral pixelHeight)
        let raster index = do
              ft_Load_Glyph face index FT_LOAD_RENDER
              slot <- peek face >>= peek . frGlyph
              rasterOf slot
        missing <- raster 0
        drawn <- fmap concat . forM (nub chars) $ \c -> do
          index <- ft_Get_Char_Index face (fromIntegral (ord c))
          if index == 0 then pure [] else (\r -> [(c, r)]) <$> raster index
        pure (missing, drawn)

-- | Load a font from the bytes of a TrueType or OpenType file, at the given
-- pixel height, with the glyphs of the given characters. A character the font
-- has no glyph for is drawn as the font's "missing glyph".
--
-- This creates a texture, so it must run on the thread whose OpenGL context is
-- current: after the 'Tenpo.ECS.GLFW.Window' has been spawned. Fails with an
-- 'IOError' if FreeType cannot read the font or the glyphs do not fit.
loadFont :: ByteString -> Int -> [Char] -> IO Font
loadFont bytes pixelHeight chars = do
  (fallback, rasters) <- rasterizeFont bytes pixelHeight chars
  let sizeOf (Raster g _) = (glyphWidth g, glyphHeight g)
      items = ('\0', sizeOf fallback) : [(c, sizeOf r) | (c, r) <- rasters]
  (height, positions) <-
    maybe (ioError (userError "loadFont: a glyph is wider than the atlas")) pure (packShelves atlasWidth items)
  let atlasHeight = nextPowerOfTwo height
      place c (Raster g pixels) =
        let (x, y) = Map.findWithDefault (0, 0) c positions
         in (g {glyphAtlasX = x, glyphAtlasY = y}, pixels)
      placedFallback = place '\0' fallback
      placed = [(c, place c r) | (c, r) <- rasters]
      pixelData = composeAtlas atlasWidth atlasHeight (placedFallback : map snd placed)
  texture <- uploadAlpha atlasWidth atlasHeight pixelData
  pure
    Font
      { fontTexture = texture,
        fontAtlasSize = (atlasWidth, atlasHeight),
        fontGlyphs = Map.fromList [(c, g) | (c, (g, _)) <- placed],
        fontFallback = fst placedFallback
      }

-- | Read the glyph that was just rendered into the slot.
rasterOf :: FT_GlyphSlotRec -> IO Raster
rasterOf slot = do
  let FT_Bitmap {bRows = rows, bWidth = width, bPitch = pitch, bBuffer = buffer, bPixel_mode = mode} = gsrBitmap slot
      h = fromIntegral rows
      w = fromIntegral width
  when (w > 0 && h > 0) $ do
    unless (mode == FT_PIXEL_MODE_GRAY) (ioError (userError "loadFont: only grayscale glyphs are supported"))
    when (pitch < 0) (ioError (userError "loadFont: a glyph bitmap has a negative pitch"))
  pixels <- B.concat <$> mapM (\r -> B.packCStringLen (castPtr (buffer `plusPtr` (r * fromIntegral pitch)), w)) [0 .. h - 1]
  pure
    ( Raster
        GlyphInfo
          { glyphAdvance = fromIntegral (vX (gsrAdvance slot)) / 64,
            glyphBearingX = fromIntegral (gsrBitmap_left slot),
            glyphBearingY = fromIntegral (gsrBitmap_top slot),
            glyphWidth = w,
            glyphHeight = h,
            glyphAtlasX = 0,
            glyphAtlasY = 0
          }
        pixels
    )

-- | The atlas bytes, one per pixel, row by row from the top.
composeAtlas :: Int -> Int -> [(GlyphInfo, B.ByteString)] -> B.ByteString
composeAtlas width height glyphs = BI.unsafeCreate (width * height) $ \dst -> do
  fillBytes dst 0 (width * height)
  forM_ glyphs $ \(g, pixels) -> BU.unsafeUseAsCString pixels $ \src ->
    forM_ [0 .. glyphHeight g - 1] $ \row ->
      copyBytes
        (dst `plusPtr` ((glyphAtlasY g + row) * width + glyphAtlasX g))
        (castPtr src `plusPtr` (row * glyphWidth g))
        (glyphWidth g)

-- | Create an alpha texture from the bytes.
uploadAlpha :: Int -> Int -> B.ByteString -> IO GL.TextureObject
uploadAlpha width height bytes = BU.unsafeUseAsCString bytes $ \ptr -> do
  texture <- GL.genObjectName
  GL.textureBinding GL.Texture2D GL.$= Just texture
  GL.rowAlignment GL.Unpack GL.$= 1
  GL.textureFilter GL.Texture2D GL.$= ((GL.Linear', Nothing), GL.Linear')
  GL.textureWrapMode GL.Texture2D GL.S GL.$= (GL.Repeated, GL.ClampToEdge)
  GL.textureWrapMode GL.Texture2D GL.T GL.$= (GL.Repeated, GL.ClampToEdge)
  GL.texImage2D
    GL.Texture2D
    GL.NoProxy
    0
    GL.Alpha'
    (GL.TextureSize2D (fromIntegral width) (fromIntegral height))
    0
    (GL.PixelData GL.Alpha GL.UnsignedByte (castPtr ptr))
  pure texture
