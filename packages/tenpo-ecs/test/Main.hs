module Main (main) where

import Data.Set qualified as Set
import Tenpo.ECS
  ( Children (Children),
    Component (componentOnRemove),
    Parent (Parent),
    Query,
    bundle,
    despawn,
    entity,
    lookup,
    query,
    queryMap,
    queryMapWith_,
    remove,
    runAccess_,
    runQuery,
    runQueryFiltered,
    spawn,
    system,
    with,
    without,
  )
import Test.Hspec (describe, hspec, it, shouldBe)
import Prelude hiding (lookup)

newtype Position = Position Int deriving (Eq, Show)

newtype Velocity = Velocity Int deriving (Eq, Show)

data Marker = Marker deriving (Eq, Show)

instance (Monad m) => Component m Position

instance (Monad m) => Component m Velocity

instance (Monad m) => Component m Marker

main :: IO ()
main = hspec $ do
  describe "spawn and lookup" $ do
    it "returns what was spawned" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
        (,) <$> lookup e <*> lookup e
      result `shouldBe` (Just (Position 1), Just (Velocity 2) :: Maybe Velocity)

    it "returns Nothing for a missing component" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        lookup e
      result `shouldBe` (Nothing :: Maybe Velocity)

    it "removes a component" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        removed <- remove e
        after <- lookup e
        pure (removed, after :: Maybe Position)
      result `shouldBe` (Just (Position 1), Nothing)

  describe "queries" $ do
    it "matches entities that have every queried component" $ do
      result <- runAccess_ $ do
        _ <- spawn (bundle (Position 1))
        _ <- spawn (bundle (Position 2) <> bundle (Velocity 5))
        system (runQuery ((,) <$> query <*> (query :: Query IO Velocity)))
      result `shouldBe` pure (Position 2, Velocity 5)

    it "writes the result of queryMap back" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        _ <- system (runQuery (queryMap (\(Position p) -> Position (p + 10))))
        lookup e
      result `shouldBe` Just (Position 11)

    it "updates a component from another one with queryMapWith_" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1) <> bundle (Velocity 3))
        _ <- system (runQuery (queryMapWith_ (\(Velocity v) (Position p) -> Position (p + v)) query))
        lookup e
      result `shouldBe` Just (Position 4)

    it "respects with and without filters" $ do
      result <- runAccess_ $ do
        a <- spawn (bundle (Position 1) <> bundle Marker)
        _ <- spawn (bundle (Position 2))
        withMarker <- system (runQueryFiltered entity (with @Marker))
        withoutMarker <- system (runQueryFiltered ((,) <$> entity <*> (query :: Query IO Position)) (without @Marker))
        pure (a, withMarker, fmap snd withoutMarker)
      let (a, withMarker, withoutMarker) = result
      withMarker `shouldBe` pure a
      withoutMarker `shouldBe` pure (Position 2)

  describe "hierarchy" $ do
    it "keeps Children up to date through Parent" $ do
      result <- runAccess_ $ do
        parent <- spawn mempty
        c1 <- spawn (bundle (Parent parent))
        c2 <- spawn (bundle (Parent parent))
        children <- lookup parent
        pure (children, Set.fromList [c1, c2])
      fst result `shouldBe` Just (Children (snd result))

    it "removes a despawned child from its parent" $ do
      result <- runAccess_ $ do
        parent <- spawn mempty
        child <- spawn (bundle (Parent parent))
        despawn child
        lookup parent
      result `shouldBe` Just (Children Set.empty)

  describe "despawn" $ do
    it "removes every component of the entity" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
        despawn e
        (,) <$> lookup e <*> lookup e
      result `shouldBe` (Nothing :: Maybe Position, Nothing :: Maybe Velocity)
