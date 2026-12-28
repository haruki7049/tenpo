{-# LANGUAGE TemplateHaskell #-}

-- | Assets embedded in the executable that are not audio.
module Assets
  ( fontBytes,
    fontLicense,
    defaultChart,
  )
where

import ChartFile (ChartFile, parseChart)
import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile)

-- | M PLUS 2 Regular, licensed under the SIL Open Font License 1.1.
fontBytes :: ByteString
fontBytes = $(embedFile "assets/fonts/MPLUS2-Regular.ttf")

-- | The copyright notice and the license text of the font. The license asks
-- every copy of the font to carry them, so the executable prints them with
-- @tenpo license@.
fontLicense :: ByteString
fontLicense = $(embedFile "assets/fonts/OFL.txt")

-- | The chart that is played when no chart file is given
-- (@assets/charts/chart.json@). A test checks that it is valid.
defaultChart :: ChartFile
defaultChart = either error id (parseChart $(embedFile "assets/charts/chart.json"))
