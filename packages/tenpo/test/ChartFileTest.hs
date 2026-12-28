{-# LANGUAGE TemplateHaskell #-}

module ChartFileTest
  ( test_chartFileParse,
    test_chartFileSong,
    test_chartFileSongErrors,
    test_chartFileSample,
    test_chartFileErrors,
    test_chartFileDefault,
    test_chartFileProperties,
  )
where

import Assets (defaultChart)
import Chart (Note (Note, noteLane, noteTime))
import ChartFile (ChartFile (ChartFile, chartBpm, chartLanes, chartNotes, chartOffset, chartSong, chartTitle), chartSongPath, parseChart)
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft)
import Data.FileEmbed (embedFile)
import Data.List (intercalate, isInfixOf)
import Test.QuickCheck (Positive (Positive), choose, counterexample, forAll, listOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

-- | A chart file with the given header values and the given JSON notes.
chartText :: String -> String -> String -> String -> BC.ByteString
chartText bpm offset lanes notes =
  BC.pack $
    "{\"title\": \"t\", \"bpm\": "
      ++ bpm
      ++ ", \"offset\": "
      ++ offset
      ++ ", \"lanes\": "
      ++ lanes
      ++ ", \"notes\": ["
      ++ notes
      ++ "]}"

-- | The error of a chart file that must not be accepted.
errorOf :: BC.ByteString -> IO String
errorOf bytes = case parseChart bytes of
  Left err -> pure err
  Right cf -> assertFailure ("accepted: " ++ show cf)

test_chartFileParse :: TestTree
test_chartFileParse =
  testGroup
    "ChartFile.parseChart"
    [ testCase "reads the header and turns beats into seconds" $
        parseChart (chartText "120" "1.5" "2" "{\"beat\": 0, \"lane\": 0}, {\"beat\": 2.5, \"lane\": 1}")
          @?= Right (ChartFile "t" 120 1.5 2 [Note 1.5 0, Note 2.75 1] Nothing),
      testCase "puts the notes in the order of their time" $
        fmap (map noteTime . chartNotes) (parseChart (chartText "60" "0" "1" "{\"beat\": 2, \"lane\": 0}, {\"beat\": 0, \"lane\": 0}, {\"beat\": 1, \"lane\": 0}"))
          @?= Right [0, 1, 2],
      testCase "keeps the order of notes at the same time" $
        fmap (map noteLane . chartNotes) (parseChart (chartText "60" "0" "3" "{\"beat\": 1, \"lane\": 2}, {\"beat\": 1, \"lane\": 0}, {\"beat\": 1, \"lane\": 1}"))
          @?= Right [2, 0, 1],
      testCase "accepts a chart without notes" $
        fmap chartNotes (parseChart (chartText "120" "0" "2" "")) @?= Right [],
      testCase "accepts a negative offset" $
        fmap (map noteTime . chartNotes) (parseChart (chartText "60" "-1" "1" "{\"beat\": 3, \"lane\": 0}"))
          @?= Right [2],
      testCase "ignores a time, and places the note by its beat" $
        parseChart (chartText "60" "0" "1" "{\"beat\": 1, \"time\": 9, \"lane\": 0}")
          @?= Right (ChartFile "t" 60 0 1 [Note 1 0] Nothing),
      testCase "ignores fields that it does not know, such as a comment" $
        parseChart
          ( BC.pack
              "{\"comment\": \"x\", \"title\": \"t\", \"bpm\": 60, \"offset\": 0, \"lanes\": 1, \"notes\": [{\"beat\": 1, \"lane\": 0, \"comment\": \"y\"}]}"
          )
          @?= Right (ChartFile "t" 60 0 1 [Note 1 0] Nothing)
    ]

test_chartFileErrors :: TestTree
test_chartFileErrors =
  testGroup
    "ChartFile.parseChart rejects"
    [ testCase "text that is not JSON" $ assertBool "accepted" (isLeft (parseChart (BC.pack "not json"))),
      testCase "a chart that is not an object" $ assertBool "accepted" (isLeft (parseChart (BC.pack "[]"))),
      testCase "every missing field" $
        mapM_
          (\field -> assertBool field (isLeft (parseChart (BC.pack (without field)))))
          ["title", "bpm", "offset", "lanes", "notes"],
      testCase "a bpm that is zero or negative" $ do
        assertBool "0" (isLeft (parseChart (chartText "0" "0" "1" "")))
        assertBool "-120" (isLeft (parseChart (chartText "-120" "0" "1" ""))),
      testCase "a bpm or an offset that is not finite" $ do
        assertBool "bpm" (isLeft (parseChart (chartText "1e999" "0" "1" "")))
        assertBool "offset" (isLeft (parseChart (chartText "120" "1e999" "1" ""))),
      testCase "a chart without lanes" $ assertBool "accepted" (isLeft (parseChart (chartText "120" "0" "0" ""))),
      testCase "a lane that does not exist, and says which note" $ do
        err <- errorOf (chartText "120" "0" "2" "{\"beat\": 0, \"lane\": 0}, {\"beat\": 1, \"lane\": 2}")
        assertBool err ("notes[1]" `isInfixOf` err && "lane 2" `isInfixOf` err),
      testCase "a negative lane" $
        assertBool "accepted" (isLeft (parseChart (chartText "120" "0" "2" "{\"beat\": 0, \"lane\": -1}"))),
      testCase "a negative beat, and says which note" $ do
        err <- errorOf (chartText "120" "0" "2" "{\"beat\": -0.5, \"lane\": 0}")
        assertBool err ("notes[0]" `isInfixOf` err && "beat" `isInfixOf` err),
      testCase "a note without a beat or a lane" $ do
        assertBool "beat" (isLeft (parseChart (chartText "120" "0" "2" "{\"lane\": 0}")))
        assertBool "lane" (isLeft (parseChart (chartText "120" "0" "2" "{\"beat\": 0}"))),
      testCase "a note that gives only a time, because the time is ignored" $ do
        err <- errorOf (chartText "120" "0" "2" "{\"time\": 1.5, \"lane\": 0}")
        assertBool err ("beat" `isInfixOf` err),
      testCase "a lane that is not a whole number" $
        assertBool "accepted" (isLeft (parseChart (chartText "120" "0" "2" "{\"beat\": 0, \"lane\": 0.5}"))),
      testCase "a note whose time is not finite" $
        assertBool "accepted" (isLeft (parseChart (chartText "1e-300" "0" "1" "{\"beat\": 1e300, \"lane\": 0}")))
    ]
  where
    -- The complete chart, minus one field.
    without field =
      "{"
        ++ concat
          [ entry ++ ", "
          | (name, entry) <-
              [ ("title", "\"title\": \"t\""),
                ("bpm", "\"bpm\": 120"),
                ("offset", "\"offset\": 0"),
                ("lanes", "\"lanes\": 1")
              ],
            name /= field
          ]
        ++ (if field == "notes" then "\"comment\": \"\"" else "\"notes\": []")
        ++ "}"

test_chartFileDefault :: TestTree
test_chartFileDefault =
  testGroup
    "the default chart (assets/charts/chart.json)"
    [ testCase "has the header that the file gives" $
        (chartTitle defaultChart, chartBpm defaultChart, chartOffset defaultChart, chartLanes defaultChart)
          @?= ("Prototype", 120, 1.5, 2),
      testCase "names no song, so that the embedded song is played" $
        chartSong defaultChart @?= Nothing,
      testCase "has ten notes, one every half second from 1.5 s, alternating between the lanes" $
        chartNotes defaultChart
          @?= [Note (1.5 + 0.5 * fromIntegral i) (i `mod` 2) | i <- [0 .. 9 :: Int]]
    ]

test_chartFileProperties :: TestTree
test_chartFileProperties =
  testGroup
    "ChartFile.parseChart properties"
    [ testProperty "places a note at offset + beat * 60 / bpm" $
        forAll (choose (1, 300 :: Int)) $ \bpm ->
          forAll (choose (-40, 40 :: Int)) $ \offset4 ->
            forAll (choose (0, 400 :: Int)) $ \beat4 ->
              let offset = fromIntegral offset4 / 4 :: Double
                  beat = fromIntegral beat4 / 4 :: Double
               in fmap (map noteTime . chartNotes) (parseChart (chartText (show bpm) (show offset) "1" ("{\"beat\": " ++ show beat ++ ", \"lane\": 0}")))
                    === Right [offset + beat * 60 / fromIntegral bpm],
      testProperty "keeps every note and orders them by time" $
        forAll (listOf (choose (0, 400 :: Int))) $ \beats ->
          let note b = "{\"beat\": " ++ show (fromIntegral b / 4 :: Double) ++ ", \"lane\": 0}"
           in case parseChart (chartText "120" "0" "1" (intercalate "," (map note beats))) of
                Left err -> counterexample err False
                Right cf ->
                  let times = map noteTime (chartNotes cf)
                   in length times === length beats .&&. and (zipWith (<=) times (drop 1 times)) === True,
      testProperty "takes any positive bpm" $ \(Positive bpm) ->
        isLeft (parseChart (chartText (show (bpm :: Double)) "0" "1" "")) === False
    ]

-- | A chart file with one note and the given JSON value as its @song@.
withSong :: String -> BC.ByteString
withSong song =
  BC.pack $
    "{\"title\": \"t\", \"bpm\": 60, \"offset\": 0, \"lanes\": 1, \"song\": "
      ++ song
      ++ ", \"notes\": [{\"beat\": 1, \"lane\": 0}]}"

-- | What 'parseChart' makes of a chart with the given @song@.
songOf :: String -> Either String (Maybe FilePath)
songOf = fmap chartSong . parseChart . withSong

test_chartFileSong :: TestTree
test_chartFileSong =
  testGroup
    "ChartFile.parseChart reads the song"
    [ testCase "has no song when the field is missing or null" $ do
        fmap chartSong (parseChart (chartText "60" "0" "1" "")) @?= Right Nothing
        songOf "null" @?= Right Nothing,
      testCase "reads a file name" $ songOf "\"song.wav\"" @?= Right (Just "song.wav"),
      testCase "reads a path inside the directory" $ do
        songOf "\"audio/song.wav\"" @?= Right (Just "audio/song.wav")
        songOf "\"./song.wav\"" @?= Right (Just "./song.wav")
        songOf "\"a/../song.wav\"" @?= Right (Just "a/../song.wav"),
      testCase "puts the song next to the chart file" $ do
        let song name = either (const Nothing) (chartSongPath "dir/sub/chart.json") (parseChart (withSong name))
        song "\"song.wav\"" @?= Just "dir/sub/song.wav"
        song "\"audio/song.wav\"" @?= Just "dir/sub/audio/song.wav"
        song "null" @?= Nothing
        either (const Nothing) (chartSongPath "chart.json") (parseChart (withSong "\"song.wav\"")) @?= Just "./song.wav"
    ]

test_chartFileSongErrors :: TestTree
test_chartFileSongErrors =
  testGroup
    "ChartFile.parseChart rejects a song"
    [ testCase "that is empty" $ assertBool "accepted" (isLeft (songOf "\"\"")),
      testCase "that is an absolute path" $ do
        err <- errorOf (withSong "\"/etc/song.wav\"")
        assertBool err ("relative" `isInfixOf` err),
      testCase "that climbs out of the directory" $ do
        mapM_
          (\p -> assertBool p (isLeft (songOf (show p))))
          ["../song.wav", "..", "a/../../song.wav", "a/b/../../../song.wav", "./../song.wav"]
        err <- errorOf (withSong "\"../song.wav\"")
        assertBool err ("inside" `isInfixOf` err),
      testCase "that is not a string" $ do
        assertBool "number" (isLeft (songOf "1"))
        assertBool "list" (isLeft (songOf "[\"song.wav\"]"))
    ]

-- | The sample song directory, embedded so that the test needs no path at run time.
sampleChart, sampleSong :: BC.ByteString
sampleChart = $(embedFile "songs/sample/chart.json")
sampleSong = $(embedFile "songs/sample/song.wav")

test_chartFileSample :: TestTree
test_chartFileSample =
  testGroup
    "the sample song (songs/sample)"
    [ testCase "has a valid chart that names its audio file" $
        fmap chartSong (parseChart sampleChart) @?= Right (Just "song.wav"),
      testCase "has an audio file that is a WAVE file" $
        BC.take 4 sampleSong @?= BC.pack "RIFF"
    ]
