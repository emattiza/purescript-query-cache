module Test.Main where

import Prelude

import Data.Either (Either(..))
import Data.Lens (Lens')
import Data.Lens.Record (prop)
import Data.Maybe (Maybe(..))
import Data.QueryCache (QueryCache)
import Data.QueryCache as QC
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, delay)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Type.Proxy (Proxy(..))

type TestState =
  { items :: QueryCache String Int
  }

_items :: Lens' TestState (QueryCache String Int)
_items = prop (Proxy :: Proxy "items")

initialState :: Milliseconds -> Int -> TestState
initialState staleTime maxEntries =
  { items: QC.empty staleTime maxEntries }

spec :: Spec Unit
spec = describe "Data.QueryCache" do

  describe "staleness and deduplication" do
    it "fetches on cache miss and skips while fresh" do
      fetchCount <- liftEffect $ Ref.new 0
      spinnerCount <- liftEffect $ Ref.new 0

      let
        fetcher :: Aff Unit
        fetcher = liftEffect $ Ref.modify_ (_ + 1) fetchCount

        onSpinner :: Aff Unit
        onSpinner = liftEffect $ Ref.modify_ (_ + 1) spinnerCount

        s0 = initialState (Milliseconds 5000.0) 10

      -- First call: cache miss triggers spinner + fetcher
      s1 <- QC.runQuery _items "k1" fetcher onSpinner s0
      QC.isFetching "k1" s1.items `shouldEqual` true
      (liftEffect $ Ref.read fetchCount) >>= (_ `shouldEqual` 1)
      (liftEffect $ Ref.read spinnerCount) >>= (_ `shouldEqual` 1)

      -- Duplicate call while in-flight: skipped
      _ <- QC.runQuery _items "k1" fetcher onSpinner s1
      (liftEffect $ Ref.read fetchCount) >>= (_ `shouldEqual` 1)

      -- Settle query and query again while fresh: skipped
      s2 <- QC.settleQuery _items "k1" (Right 42) s1
      QC.isFetching "k1" s2.items `shouldEqual` false
      QC.lookup "k1" s2.items `shouldEqual` Just 42

      _ <- QC.runQuery _items "k1" fetcher onSpinner s2
      (liftEffect $ Ref.read fetchCount) >>= (_ `shouldEqual` 1)

    it "revalidates silently once staleTime has elapsed" do
      fetchCount <- liftEffect $ Ref.new 0
      spinnerCount <- liftEffect $ Ref.new 0

      let
        fetcher = liftEffect $ Ref.modify_ (_ + 1) fetchCount
        onSpinner = liftEffect $ Ref.modify_ (_ + 1) spinnerCount
        s0 = initialState (Milliseconds 10.0) 10

      s1 <- QC.settleQuery _items "k1" (Right 100) s0
      delay (Milliseconds 20.0)

      -- Stale hit: forks fetcher without triggering spinner
      s2 <- QC.runQuery _items "k1" fetcher onSpinner s1
      QC.isFetching "k1" s2.items `shouldEqual` true
      QC.lookup "k1" s2.items `shouldEqual` Just 100
      (liftEffect $ Ref.read fetchCount) >>= (_ `shouldEqual` 1)
      (liftEffect $ Ref.read spinnerCount) >>= (_ `shouldEqual` 0)

  describe "fiber cancellation" do
    it "aborts an in-flight fiber before it completes" do
      completed <- liftEffect $ Ref.new false

      let
        slowFetcher = do
          delay (Milliseconds 50.0)
          liftEffect $ Ref.write true completed

        s0 = initialState (Milliseconds 5000.0) 10

      s1 <- QC.runQuery _items "k1" slowFetcher (pure unit) s0
      QC.isFetching "k1" s1.items `shouldEqual` true

      s2 <- QC.cancelQuery _items "k1" s1
      QC.isFetching "k1" s2.items `shouldEqual` false

      -- Wait past the original delay to confirm fiber was killed
      delay (Milliseconds 60.0)
      (liftEffect $ Ref.read completed) >>= (_ `shouldEqual` false)

  describe "optimistic updates and rollback" do
    it "applies an immediate update and restores snapshot on rollback" do
      let s0 = initialState (Milliseconds 5000.0) 10
      s1 <- QC.settleQuery _items "k1" (Right 10) s0

      let { model: optimistic, snapshot } = QC.optimisticUpdate _items "k1" (_ + 5) s1
      QC.lookup "k1" optimistic.items `shouldEqual` Just 15

      let rolledBack = optimistic { items = QC.restoreEntry "k1" snapshot optimistic.items }
      QC.lookup "k1" rolledBack.items `shouldEqual` Just 10

  describe "placeholder fallback (keepPreviousData)" do
    it "falls back to previous key when active key is a cache miss" do
      let s0 = initialState (Milliseconds 5000.0) 10
      s1 <- QC.settleQuery _items "page-1" (Right 111) s0

      QC.lookupWithPlaceholder "page-2" (Just "page-1") s1.items `shouldEqual`
        Just { data: 111, isPlaceholder: true, isFetching: false }

      s2 <- QC.settleQuery _items "page-2" (Right 222) s1
      QC.lookupWithPlaceholder "page-2" (Just "page-1") s2.items `shouldEqual`
        Just { data: 222, isPlaceholder: false, isFetching: false }

  describe "LRU eviction" do
    it "evicts the least-recently-used entry when maxEntries is exceeded" do
      let s0 = initialState (Milliseconds 10000.0) 2

      s1 <- QC.settleQuery _items "a" (Right 1) s0
      delay (Milliseconds 5.0)
      s2 <- QC.settleQuery _items "b" (Right 2) s1
      delay (Milliseconds 5.0)

      -- Access "a" so "b" becomes least-recently-used
      s3 <- QC.runQuery _items "a" (pure unit) (pure unit) s2
      delay (Milliseconds 5.0)

      -- Insert "c"; should evict "b"
      s4 <- QC.settleQuery _items "c" (Right 3) s3

      QC.lookup "a" s4.items `shouldEqual` Just 1
      QC.lookup "b" s4.items `shouldEqual` Nothing
      QC.lookup "c" s4.items `shouldEqual` Just 3

  describe "serialization and hydration" do
    it "round-trips entries through JSON" do
      let s0 = initialState (Milliseconds 10000.0) 5
      s1 <- QC.settleQuery _items "a" (Right 1) s0
      s2 <- QC.settleQuery _items "b" (Right 2) s1

      let hydrated = QC.hydrate (Milliseconds 10000.0) 5 (QC.serialize s2.items)
      QC.lookup "a" hydrated `shouldEqual` Just 1
      QC.lookup "b" hydrated `shouldEqual` Just 2

main :: Effect Unit
main = runSpecAndExitProcess [consoleReporter] spec
