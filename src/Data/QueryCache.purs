module Data.QueryCache
  ( CacheEntry
  , FetchAction(..)
  , QueryCache
  , QueryView
  , empty
  , lookup
  , lookupEntry
  , lookupWithPlaceholder
  , isFetching
  , check
  , runQuery
  , settleQuery
  , cancelQuery
  , cancelAll
  , insert
  , updateValue
  , delete
  , restoreEntry
  , optimisticUpdate
  , invalidate
  , invalidateAll
  , serialize
  , hydrate
  ) where

import Prelude

import Data.Array (mapMaybe)
import Data.DateTime.Instant (Instant, diff, instant, unInstant)
import Data.Either (Either(..))
import Data.Foldable (minimumBy)
import Data.Lens (Lens', over, view)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (traverse_)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, Fiber, error, forkAff, killFiber)
import Effect.Class (liftEffect)
import Effect.Now as Now
import Yoga.JSON (class ReadForeign, class WriteForeign, readJSON, writeJSON)

type CacheEntry v =
  { value :: v
  , fetchedAt :: Instant
  , lastAccessed :: Instant
  }

newtype QueryCache k v = QueryCache
  { staleTime :: Milliseconds
  , maxEntries :: Int
  , entries :: Map k (CacheEntry v)
  , inFlight :: Map k (Fiber Unit)
  }

data FetchAction
  = SkipFetch        -- Fresh or already in-flight
  | FetchSilent      -- Stale, render cached value while revalidating
  | FetchWithSpinner -- Cache miss, show loading UI

type QueryView v =
  { data :: v
  , isPlaceholder :: Boolean
  , isFetching :: Boolean
  }

type PersistedEntry k v =
  { key :: k
  , value :: v
  , fetchedAtMs :: Number
  }

-- | Create an empty QueryCache with a freshness window and LRU entry cap
empty :: forall k v. Milliseconds -> Int -> QueryCache k v
empty staleTime maxEntries = QueryCache
  { staleTime
  , maxEntries: max 1 maxEntries
  , entries: Map.empty
  , inFlight: Map.empty
  }

-- | Find the item with key k of Ord k in QueryCache k v
-- | You may not find anything, so Maybe v
lookup :: forall k v. Ord k => k -> QueryCache k v -> Maybe v
lookup key (QueryCache { entries }) = _.value <$> Map.lookup key entries

-- | Find the cache entry with key k of Ord k in QueryCache k v
-- | You may not find anything, so Maybe (CacheEntry v)
-- | See CacheEntry for things other than v you can see about the item returned
lookupEntry :: forall k v. Ord k => k -> QueryCache k v -> Maybe (CacheEntry v)
lookupEntry key (QueryCache { entries }) = Map.lookup key entries

-- | Find the cache entry's fetching status with key k of Ord k in QueryCache k v
isFetching :: forall k v. Ord k => k -> QueryCache k v -> Boolean
isFetching key (QueryCache { inFlight }) = Map.member key inFlight

-- | Lookup active key, falling back to a previous key (e.g., for pagination)
lookupWithPlaceholder
  :: forall k v
   . Ord k
  => k
  -> Maybe k
  -> QueryCache k v
  -> Maybe (QueryView v)
lookupWithPlaceholder activeKey maybePrevKey qc =
  let
    fetching = isFetching activeKey qc
  in
    case lookup activeKey qc of
      Just val ->
        Just { data: val, isPlaceholder: false, isFetching: fetching }
      Nothing ->
        case maybePrevKey >>= \prev -> lookup prev qc of
          Just prevVal ->
            Just { data: prevVal, isPlaceholder: true, isFetching: fetching }
          Nothing ->
            Nothing

-- | Determine whether a query needs to hit the network
check :: forall k v. Ord k => Instant -> k -> QueryCache k v -> FetchAction
check now key (QueryCache { staleTime, entries, inFlight })
  | Map.member key inFlight = SkipFetch
  | otherwise = case Map.lookup key entries of
      Nothing -> FetchWithSpinner
      Just entry
        | diff now entry.fetchedAt > staleTime -> FetchSilent
        | otherwise -> SkipFetch

-- | Check staleness via a Lens, update LRU access time, and fork the fetcher if needed
runQuery
  :: forall model k v
   . Ord k
  => Lens' model (QueryCache k v)
  -> k
  -> Aff Unit
  -> Aff Unit
  -> model
  -> Aff model
runQuery cacheLens key fetcher onSpinner model = do
  now <- liftEffect Now.now
  case check now key (view cacheLens model) of
    SkipFetch ->
      pure $ over cacheLens (touch now key) model

    FetchSilent -> do
      fiber <- forkAff fetcher
      pure $ over cacheLens (insertFiber key fiber <<< touch now key) model

    FetchWithSpinner -> do
      onSpinner
      fiber <- forkAff fetcher
      pure $ over cacheLens (insertFiber key fiber) model

-- | Store fresh data on Right and remove the completed Fiber from `inFlight`
settleQuery
  :: forall model k v e
   . Ord k
  => Lens' model (QueryCache k v)
  -> k
  -> Either e v
  -> model
  -> Aff model
settleQuery cacheLens key result model = do
  now <- liftEffect Now.now
  pure $ over cacheLens (removeFiber key <<< applyResult now) model
  where
  applyResult now qc = case result of
    Right val -> insert now key val qc
    Left _ -> qc

-- | Abort an in-flight request (initial or background) for a specific key
cancelQuery
  :: forall model k v
   . Ord k
  => Lens' model (QueryCache k v)
  -> k
  -> model
  -> Aff model
cancelQuery cacheLens key model = do
  let QueryCache qc = view cacheLens model
  case Map.lookup key qc.inFlight of
    Just fiber -> do
      killFiber (error "Query aborted") fiber
      pure $ over cacheLens (removeFiber key) model
    Nothing ->
      pure model

-- | Abort all active requests in this cache
cancelAll
  :: forall model k v
   . Lens' model (QueryCache k v)
  -> model
  -> Aff model
cancelAll cacheLens model = do
  let QueryCache qc = view cacheLens model
  traverse_ (killFiber (error "All queries aborted")) qc.inFlight
  pure $ over cacheLens (\(QueryCache c) -> QueryCache (c { inFlight = Map.empty })) model

-- | Insert a fresh value and enforce the LRU `maxEntries` cap
insert :: forall k v. Ord k => Instant -> k -> v -> QueryCache k v -> QueryCache k v
insert now key value (QueryCache qc) =
  let
    nextEntries = Map.insert key
      { value
      , fetchedAt: now
      , lastAccessed: now
      }
      qc.entries
  in
    QueryCache $ qc
      { entries = evictOverflow qc.maxEntries nextEntries }

-- | Update an existing cached value in-place without changing timestamps
updateValue :: forall k v. Ord k => k -> (v -> v) -> QueryCache k v -> QueryCache k v
updateValue key fn (QueryCache qc) =
  QueryCache $ qc
    { entries = Map.update (\e -> Just (e { value = fn e.value })) key qc.entries }

-- | Remove a key completely from both `entries` and `inFlight`
delete :: forall k v. Ord k => k -> QueryCache k v -> QueryCache k v
delete key (QueryCache qc) =
  QueryCache $ qc
    { entries = Map.delete key qc.entries
    , inFlight = Map.delete key qc.inFlight
    }

-- | Restore a previously snapshotted entry (used for optimistic rollback)
restoreEntry :: forall k v. Ord k => k -> Maybe (CacheEntry v) -> QueryCache k v -> QueryCache k v
restoreEntry key maybeEntry (QueryCache qc) =
  QueryCache $ qc
    { entries = Map.alter (const maybeEntry) key qc.entries }

-- | Snapshot the prior entry, apply an optimistic transform immediately, and return both
optimisticUpdate
  :: forall model k v
   . Ord k
  => Lens' model (QueryCache k v)
  -> k
  -> (v -> v)
  -> model
  -> { model :: model, snapshot :: Maybe (CacheEntry v) }
optimisticUpdate cacheLens key fn model =
  let
    snapshot = lookupEntry key (view cacheLens model)
    nextModel = over cacheLens (updateValue key fn) model
  in
    { model: nextModel, snapshot }

-- | Mark a single entry stale while keeping its cached value for stale-while-revalidate
invalidate :: forall k v. Ord k => k -> QueryCache k v -> QueryCache k v
invalidate key (QueryCache qc) =
  QueryCache $ qc
    { entries = Map.update (\e -> Just (e { fetchedAt = bottom })) key qc.entries }

-- | Mark all entries in this cache stale
invalidateAll :: forall k v. QueryCache k v -> QueryCache k v
invalidateAll (QueryCache qc) =
  QueryCache $ qc
    { entries = map (\e -> e { fetchedAt = bottom }) qc.entries }

-- | Serialize cache entries to JSON (strips `inFlight` fibers)
serialize
  :: forall k v
   . WriteForeign k
  => WriteForeign v
  => QueryCache k v
  -> String
serialize (QueryCache { entries }) =
  let
    toPersisted (Tuple key { value, fetchedAt }) =
      let Milliseconds ms = unInstant fetchedAt
      in { key, value, fetchedAtMs: ms }

    payload :: Array (PersistedEntry k v)
    payload = map toPersisted (Map.toUnfoldable entries)
  in
    writeJSON payload

-- | Reconstruct a QueryCache from JSON, enforcing `maxEntries`
hydrate
  :: forall k v
   . Ord k
  => ReadForeign k
  => ReadForeign v
  => Milliseconds
  -> Int
  -> String
  -> QueryCache k v
hydrate staleTime maxEntries jsonStr =
  case readJSON jsonStr of
    Left _ ->
      empty staleTime maxEntries
    Right (items :: Array (PersistedEntry k v)) ->
      let
        toEntry { key, value, fetchedAtMs } =
          instant (Milliseconds fetchedAtMs) <#> \fetchedAt ->
            Tuple key { value, fetchedAt, lastAccessed: fetchedAt }

        entries = evictOverflow maxEntries $ Map.fromFoldable (mapMaybe toEntry items)
      in
        QueryCache
          { staleTime
          , maxEntries: max 1 maxEntries
          , entries
          , inFlight: Map.empty
          }

-- Internal helpers

touch :: forall k v. Ord k => Instant -> k -> QueryCache k v -> QueryCache k v
touch now key (QueryCache qc) =
  QueryCache $ qc
    { entries = Map.update (\e -> Just (e { lastAccessed = now })) key qc.entries }

insertFiber :: forall k v. Ord k => k -> Fiber Unit -> QueryCache k v -> QueryCache k v
insertFiber key fiber (QueryCache qc) =
  QueryCache $ qc { inFlight = Map.insert key fiber qc.inFlight }

removeFiber :: forall k v. Ord k => k -> QueryCache k v -> QueryCache k v
removeFiber key (QueryCache qc) =
  QueryCache $ qc { inFlight = Map.delete key qc.inFlight }

evictOverflow :: forall k v. Ord k => Int -> Map k (CacheEntry v) -> Map k (CacheEntry v)
evictOverflow maxEntries entries
  | Map.size entries <= maxEntries = entries
  | otherwise =
      case minimumBy (comparing (\(Tuple _ e) -> e.lastAccessed)) (Map.toUnfoldable entries :: Array _) of
        Just (Tuple oldestKey _) ->
          evictOverflow maxEntries (Map.delete oldestKey entries)
        Nothing ->
          entries
