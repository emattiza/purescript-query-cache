# purescript-query-cache
This is a utility type and associated functions that mimic behavior seen in
normalized Frontend caches

## Approach
This particular implementation is focused on lenses over a pure value. In other implementations,
you may have an event system and a mutated internal Map structure.

## Why
I got tired of reinventing this, so figured i'd take the time to sit down and
generalize it to my needs.

## Installation

`query-cache` is designed for 2nd-gen Spago (Registry Spago). Add it to your
project's `spago.yaml` under `workspace.extraPackages` and list `query-cache`
in your package dependencies:

```yaml
package:
  name: my-app
  dependencies:
    - aff
    - effect
    - maybe
    - now
    - prelude
    - profunctor-lenses
    - query-cache

workspace:
  packageSet:
    registry: 61.3.0
  extraPackages:
    query-cache:
      git: https://github.com/emattiza/purescript-query-cache.git
      ref: main
```

Then fetch and build it with:

```bash
spago build
```

## Quick Start

1. **Define a `QueryCache` in your state and a `Lens'` to focus on it:**

```purescript
module Main where

import Prelude
import Data.Lens (Lens')
import Data.Lens.Record (prop)
import Data.QueryCache (QueryCache)
import Data.QueryCache as QC
import Data.Time.Duration (Milliseconds(..))
import Type.Proxy (Proxy(..))

type Model =
  { posts :: QueryCache String String
  }

_posts :: Lens' Model (QueryCache String String)
_posts = prop (Proxy :: Proxy "posts")

initialModel :: Model
initialModel =
  { posts: QC.empty (Milliseconds 30000.0) 100 -- 30s staleTime, max 100 entries
  }
```

2. **Trigger deduplicated, staleness-aware queries and settle responses in `Aff`:**

```purescript
-- Forks `fetchPost` only on a cache miss or when staleTime has elapsed
loadPost :: String -> Model -> Aff Model
loadPost slug model =
  QC.runQuery _posts slug
    (fetchPostAndDispatch slug)
    (dispatch ShowSpinner)
    model

-- Stores the fresh value with a new timestamp and clears the in-flight fiber
onPostLoaded :: String -> Either String String -> Model -> Aff Model
onPostLoaded slug result model =
  QC.settleQuery _posts slug result model
```

## Recipes

### Optimistic Updates & Rollback

Snapshot the existing entry before applying an immediate UI transform, then
restore the snapshot if the mutation fails:

```purescript
-- 1. Snapshot and apply optimistic transform immediately
let { model: nextModel, snapshot } =
      QC.optimisticUpdate _posts slug (\post -> post <> " (liked)") model

-- 2. On failure, revert to exact pre-mutation state (preserving original timestamps)
onMutationFailed :: String -> Maybe (QC.CacheEntry String) -> Model -> Model
onMutationFailed slug snapshot currentModel =
  over _posts (QC.restoreEntry slug snapshot) currentModel
```

### Fiber Cancellation (`AbortController` Equivalent)

Abort an in-flight request (both initial cache misses and background refreshes)
on route changes or superseding mutations:

```purescript
-- Kills the active Aff fiber (aborting the underlying fetch/XHR) and clears `inFlight`
leavePostRoute :: String -> Model -> Aff Model
leavePostRoute slug model =
  QC.cancelQuery _posts slug model

-- Or cancel every active request in the cache at once (e.g., on logout)
clearAllRequests :: Model -> Aff Model
clearAllRequests model =
  QC.cancelAll _posts model
```

### `sessionStorage` Persistence & Hydration

Serialize entries to JSON (stripping active `Fiber` handles) and rehydrate on
startup while preserving `staleTime` and `maxEntries`:

```purescript
import Web.HTML (window)
import Web.HTML.Window (sessionStorage)
import Web.Storage.Storage (getItem, setItem)

savePosts :: Model -> Effect Unit
savePosts model = do
  storage <- sessionStorage =<< window
  setItem "posts_cache" (QC.serialize model.posts) storage

loadPosts :: Effect (QueryCache String String)
loadPosts = do
  storage <- sessionStorage =<< window
  raw <- getItem "posts_cache" storage
  pure \$ maybe (QC.empty (Milliseconds 30000.0) 100)
    (QC.hydrate (Milliseconds 30000.0) 100)
    raw
```

### Smooth Pagination (`keepPreviousData`)

Fall back to the previously loaded page while the next page fetches in the
background:

```purescript
renderPage :: String -> Maybe String -> Model -> String
renderPage activePageKey prevPageKey model =
  case QC.lookupWithPlaceholder activePageKey prevPageKey model.posts of
    Nothing ->
      "Loading..."
    Just { data: content, isPlaceholder } ->
      if isPlaceholder then content <> " (loading next page...)" else content
```



## Inspiration

- **[@tanstack/query-core](https://github.com/TanStack/query)** —
Framework-agnostic query engine (`staleTime`, `placeholderData`,
`AbortController` cancellation, and snapshot-based optimistic updates).
- **[SWR](https://github.com)** — Stale-while-revalidate caching semantics and
in-flight request deduplication.
- **[@epic-web/cachified](https://github.com/epicweb-dev/cachified)** —
Minimal, framework-agnostic key-value caching with TTL, stale-while-revalidate,
and parallel fetch deduplication.
- **[@nanostores/query](https://github.com/nanostores/query)** — Lightweight,
store-based query and mutation caching decoupled from UI component trees.
- **[lru-cache](https://github.com/isaacs/node-lru-cache)** — Bounded entry
capacity (`maxEntries`) and least-recently-used eviction mechanics.
