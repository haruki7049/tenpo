module QueryTest (test_queries, test_queriesMore, test_queryOrder) where

import Control.Exception (ErrorCall (ErrorCall), try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Vector qualified as V
import Support (Marker (Marker), Position (Position), Velocity (Velocity))
import Tenpo.ECS
  ( Access,
    EntityID (EntityID),
    Query,
    bundle,
    despawn,
    entity,
    insert,
    query,
    queryFilter,
    queryMap,
    queryMapM,
    queryMapWith_,
    queryMaybe,
    readQuery,
    runAccess_,
    runQuery,
    runQueryFiltered,
    runQuerySingle,
    runQuerySingleMaybe,
    spawn,
    spawn_,
    system,
    with,
    without,
  )
import Tenpo.ECS qualified as ECS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

test_queries :: TestTree
test_queries =
  testGroup
    "queries"
    [ testCase "matches entities that have every queried component" $ do
        result <- runAccess_ $ do
          _ <- spawn (bundle (Position 1))
          _ <- spawn (bundle (Position 2) <> bundle (Velocity 5))
          system (runQuery ((,) <$> query <*> (query :: Query IO Velocity)))
        result @?= pure (Position 2, Velocity 5),
      testCase "writes the result of queryMap back" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1))
          _ <- system (runQuery (queryMap (\(Position p) -> Position (p + 10))))
          ECS.lookup e
        result @?= Just (Position 11),
      testCase "updates a component from another one with queryMapWith_" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1) <> bundle (Velocity 3))
          _ <- system (runQuery (queryMapWith_ (\(Velocity v) (Position p) -> Position (p + v)) query))
          ECS.lookup e
        result @?= Just (Position 4),
      testCase "respects with and without filters" $ do
        result <- runAccess_ $ do
          a <- spawn (bundle (Position 1) <> bundle Marker)
          _ <- spawn (bundle (Position 2))
          withMarker <- system (runQueryFiltered entity (with @Marker))
          withoutMarker <- system (runQueryFiltered ((,) <$> entity <*> (query :: Query IO Position)) (without @Marker))
          pure (a, withMarker, fmap snd withoutMarker)
        let (a, withMarker, withoutMarker) = result
        withMarker @?= pure a
        withoutMarker @?= pure (Position 2)
    ]

test_queriesMore :: TestTree
test_queriesMore =
  testGroup
    "queries, more"
    [ testCase "matches entities without components when the query needs none" $ do
        result <- runAccess_ $ do
          _ <- spawn mempty
          _ <- spawn (bundle (Position 1))
          system (runQuery entity)
        length result @?= 2,
      testCase "returns entities in ascending id order" $ do
        (ids, found) <- runAccess_ $ do
          ids <- sequence [spawn (bundle (Position n)) | n <- [1 .. 5]]
          found <- system (runQuery entity)
          pure (ids, V.toList found)
        found @?= ids,
      testCase "does not match despawned entities" $ do
        result <- runAccess_ $ do
          a <- spawn (bundle (Position 1))
          _ <- spawn (bundle (Position 2))
          despawn a
          system (runQuery (query :: Query IO Position))
        V.toList result @?= [Position 2],
      testCase "queryMaybe yields Nothing for entities without the component" $ do
        result <- runAccess_ $ do
          _ <- spawn (bundle (Position 1) <> bundle (Velocity 3))
          _ <- spawn (bundle (Position 2))
          system (runQuery ((,) <$> (query :: Query IO Position) <*> (queryMaybe :: Query IO (Maybe Velocity))))
        V.toList result @?= [(Position 1, Just (Velocity 3)), (Position 2, Nothing)],
      testCase "queryFilter keeps only the values that satisfy the predicate" $ do
        result <- runAccess_ $ do
          mapM_ (spawn . bundle . Position) [1 .. 6]
          system (runQuery (queryFilter (\(Position p) -> even p) query))
        V.toList result @?= [Position 2, Position 4, Position 6],
      testCase "queryMapM runs its action once per matching entity" $ do
        counter <- newIORef (0 :: Int)
        result <- runAccess_ $ do
          mapM_ (spawn . bundle . Position) [1, 2, 3]
          _ <- spawn (bundle (Velocity 0))
          system (runQuery (queryMapM (\(Position p) -> modifyIORef' counter (+ 1) >> pure (Position (p * 2)))))
        readIORef counter >>= (@?= 3)
        V.toList result @?= [Position 2, Position 4, Position 6],
      testCase "readQuery does not write back, runQuery does" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1))
          _ <- system (readQuery (queryMap (\(Position p) -> Position (p + 1))))
          afterRead <- ECS.lookup e
          _ <- system (runQuery (queryMap (\(Position p) -> Position (p + 1))))
          afterRun <- ECS.lookup e
          pure (afterRead, afterRun)
        result @?= (Just (Position 1), Just (Position 2)),
      testCase "queryMapWith_ leaves entities without the written component alone" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Velocity 3))
          _ <- system (runQuery (queryMapWith_ (\(Velocity v) (Position p) -> Position (p + v)) query))
          ECS.lookup e
        result @?= (Nothing :: Maybe Position),
      testCase "combines with and without" $ do
        result <- runAccess_ $ do
          _ <- spawn (bundle (Position 1) <> bundle Marker <> bundle (Velocity 1))
          b <- spawn (bundle (Position 2) <> bundle Marker)
          _ <- spawn (bundle (Position 3))
          found <- system (runQueryFiltered entity (with @Marker <> without @Velocity))
          pure (b, V.toList found)
        result @?= (fst result, [fst result]),
      testCase "without a type nobody has matches every entity" $ do
        result <- runAccess_ $ do
          _ <- spawn (bundle (Position 1))
          _ <- spawn (bundle (Position 2))
          system (runQueryFiltered entity (without @Velocity))
        length result @?= 2,
      testCase "runQuerySingle returns the only match" $ do
        result <- runAccess_ $ do
          _ <- spawn (bundle (Position 4))
          system (runQuerySingle (query :: Query IO Position))
        result @?= Position 4,
      testCase "runQuerySingle fails with no match or with two" $ do
        throwsErrorCall (runAccess_ (system (runQuerySingle (query :: Query IO Position))))
        throwsErrorCall (runAccess_ (spawn_ (bundle (Position 1)) >> spawn_ (bundle (Position 2)) >> system (runQuerySingle (query :: Query IO Position)))),
      testCase "runQuerySingleMaybe gives Nothing for no match or two" $ do
        none <- runAccess_ (system (runQuerySingleMaybe (query :: Query IO Position)))
        none @?= Nothing
        two <- runAccess_ (spawn_ (bundle (Position 1)) >> spawn_ (bundle (Position 2)) >> system (runQuerySingleMaybe (query :: Query IO Position)))
        two @?= Nothing
        one <- runAccess_ (spawn_ (bundle (Position 1)) >> system (runQuerySingleMaybe (query :: Query IO Position)))
        one @?= Just (Position 1)
    ]

-- | Passes when the action fails with an 'ErrorCall', as 'error' does.
throwsErrorCall :: IO a -> IO ()
throwsErrorCall action = do
  result <- try action
  case result of
    Left (ErrorCall _) -> pure ()
    Right _ -> assertFailure "expected an error call"

test_queryOrder :: TestTree
test_queryOrder =
  testGroup
    "query order"
    [ testCase "lists the entities in ascending order after despawns" $ do
        (kept, found) <- runAccess_ $ do
          ids <- mapM (spawn . bundle . Position) [1 .. 50]
          let (dropped, kept) = (\xs -> ([e | (e, k) <- xs, odd k], [e | (e, k) <- xs, even k])) (zip ids [1 :: Int ..])
          mapM_ despawn dropped
          found <- system (runQuery ((,) <$> entity <*> (query :: Query IO Position)))
          pure (kept, V.toList (V.map fst found))
        found @?= kept,
      testCase "lists the entities in ascending order when components are added out of order" $ do
        (ids, found) <- runAccess_ $ do
          ids <- mapM (spawn . bundle . Position) [1 .. 10]
          let pick = [ids !! 7, ids !! 2, ids !! 4]
          mapM_ (\e -> insert e (bundle (Velocity 1))) pick
          found <- system (runQuery ((,) <$> entity <*> (query :: Query IO Velocity)))
          pure (ids, V.toList (V.map fst found))
        found @?= [ids !! 2, ids !! 4, ids !! 7],
      testCase "keeps the values of the entities that move when another one is removed" $ do
        result <- runAccess_ $ do
          ids <- mapM (spawn . bundle . Position) [1 .. 20]
          mapM_ despawn (take 1 ids <> [ids !! 9])
          mapM ECS.lookup ids :: Access IO [Maybe Position]
        map (fmap (\(Position p) -> p)) result @?= [Nothing] ++ map Just [2 .. 9] ++ [Nothing] ++ map Just [11 .. 20],
      testCase "grows with the number of entities and with the entity ids" $ do
        (many, far) <- runAccess_ $ do
          ids <- mapM (spawn . bundle . Position) [1 .. 2000]
          insert (EntityID 100000) (bundle (Position 7))
          (,) <$> (mapM ECS.lookup (drop 1990 ids) :: Access IO [Maybe Position]) <*> (ECS.lookup (EntityID 100000) :: Access IO (Maybe Position))
        map (fmap (\(Position p) -> p)) many @?= map Just [1991 .. 2000]
        fmap (\(Position p) -> p) far @?= Just 7
    ]
