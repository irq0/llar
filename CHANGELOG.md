# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [6.0.0] - 2026-12-28

### Upgrade notes

- Before upgrading, remove `:keep-orig?` from `$extract` calls.
  Use the separate source snapshot to inspect the retained input.
- Remove `src/twitter-search` and `src/twitter-timeline` from runtime
  configuration. These sources no longer load.
- Startup applies a database migration that adds the `source-snapshot` data
  type. A rollback keeps this type and stored snapshots.
- Existing items do not gain source snapshots automatically. LLAR stores a
  snapshot when content next passes through extraction. To extract stored
  HTML, configure `($extract :from :contents)` and reapply rules from the
  dashboard.

### Added

- Browser tests: Run Reader navigation against a disposable local LLAR and
  PostgreSQL instance with repeatable demo data and reset before each scenario.
  Cover list-position restoration in desktop Chromium, mobile Chromium, and mobile WebKit.
- Feed media: Read image, audio, and video attachments from RSS and Atom
  enclosures and Media RSS. Cache images locally. Normalize audio and video
  metadata for podcast downloads.
- Reddit and Reader: Keep Reddit-hosted images, gallery order, and video
  metadata. Show cached images with article content. Show attachment counts
  in Reader lists and the Reading Queue.
- Extraction: Use `($extract :from :contents)` to extract articles from received
  email or stored HTML. Use the optional CSS `:selector` to select the article
  body.
- Source snapshots: Store a sanitized copy of the input for repeat extraction
  without another download. Show this source snapshot separately in the Reader.
- Dashboard: Preview and reapply source post-processing rules to stored items.
  Open the expandable section in each source’s table details. The default
  selection is the newest 100 items from the last 30 days. Reprocessing
  preserves tags, reading progress, and annotations. It prevents updates to
  that source from running at the same time.

### Changed

- Reader: Keep main list titles the same size and weight after marking items read.
- Reader: Briefly highlight the landing paragraph after a reading step.
  Fade the highlight unless reduced motion is enabled.
- Bookmark capture: Skip the shared source workers when no capture is ready.
  This prevents empty polls from appearing overdue while sources update.
- Dependencies: Update JVM libraries, article extraction and browser tools,
  Bootstrap to 5.3.9, jQuery to 4.1.0, DataTables to 3.1.8, IBM Plex Sans and
  Sans Condensed, yt-dlp, and CI hooks.
- Article processing: Update the English and German OpenNLP tokenizer and
  part-of-speech models to 1.4.0.
- Dashboard: Keep Fetch visible. Put Mark all read, Reapply rules, and fetch
  options in the source actions menu. Use a chevron to expand source details.
- Tests: Upgrade Testcontainers to 2.0.5 and remove its unused PostgreSQL module.
- Development: Add a macOS test wrapper for Apple Container and Socktainer.
  Include test commands for agents.

### Fixed

- Reader: Protect restored list positions from late automatic scrolling and
  preview layout changes. Let touch, wheel, pointer, and keyboard input take over.
- Reader: Restore list positions without browser referrers. Preserve WebKit history
  entries during navigation and restore positions without a scroll animation.
- Reader: Keep the list position when returning through list links or using browser Reload.
  Preserve the originating batch and place the next surviving item below the toolbar.
  Make article filter links open their lists. Keep explicit list refresh at the top.
- Reader: Restore mobile double-tap paragraph scrolling by handling touch events directly.
- URLs: Encode spaces while preserving existing escapes and plus signs.
  Keep Reddit posts whose URLs contain spaces. Repair entirely encoded
  absolute and root-relative URLs.
- Reader: Show the annotation toggle in the item top bar in focus mode.
- Tests: Wait for PostgreSQL's final readiness signal before running database
  migrations. This prevents intermittent failures when integration tests start.
- Reader: Correct highlight positions when selections start or end at element
  boundaries. Reject empty highlight quotes.
- Bookmark capture: Preserve article content and source snapshots when saving
  a previously captured URL again.
- Reader: Fix translucent accent colors that mixed comma-separated RGB
  variables with slash-separated alpha values.
- Development: Fix how Stylelint 18 hooks find the shared CSS lint configuration.
- Development: Suppress false `inline def` lint warnings in the browser test setup.

### Removed

- Extraction: Remove `:keep-orig?`, which appended the original content to the
  extracted article. Use separate source snapshots instead.
- Sources: Remove `src/twitter-search`, `src/twitter-timeline`, and their
  obsolete Netty 3 dependencies. Previously stored tweet items remain readable.

## [5.1.0] - 2026-10-24

### Added

- Browser capture: Support Firefox alongside Chromium and Arc, with a shared
  WebExtensions implementation, distributable ZIP packaging, automated tests,
  and a privacy notice.

### Changed

- Reader navigation: Store list positions per browser history entry, restore
  surviving item anchors only on Back/Forward navigation, and make explicit
  reloads start at the top without adding a duplicate history entry.
- Dependencies: Update Clojure and Java libraries, Node metadata extraction and
  browser tooling, and DataTables to 3.1.4.
- Development: Migrate hooks to prek, expand actionlint and ESLint coverage,
  harden CI test-result validation and reporting, support Docker 29 in
  integration tests, optimize caches, and run GitHub-hosted jobs on Ubuntu
  26.04.

### Fixed

- Readability: Restore `:has-video` tagging when analyzed article content
  contains YouTube or Vimeo URLs.
- Database search: Discard invalid or oversized UTF-8 NLP lexemes before
  persistence and clean existing values during migration, preventing
  PostgreSQL `array_to_tsvector` failures without removing source content.

### Upgrade notes

- The browser extension now requires Firefox 140 or Chromium 121 and later.
  Existing non-loopback HTTP capture URLs must move behind HTTPS.

## [5.0.0] - 2026-08-29

### Highlights

- **Redesigned Reader.** Preview, Headlines, Gallery, Search, Reading
  Queue, Continue Reading, Gems, and Today’s Vibe now share one
  responsive, keyboard-friendly design and a clearer reading-state
  model.
- **Return to what matters.** Reading checkpoints, archive-backed Gems, and
  Related Items make it easier to resume and rediscover useful material.
- **Capture.** A durable token-authenticated safe-for-later endpoint to
  use with curl, bookmarklets, and a browser extension.
- **Podcasts: A player-friendly media library.** Retained audio and video are available
  over read-only WebDAV with artwork, subtitles, and Infuse-compatible metadata.
- **Operations.** Bounded live-reconfigurable workers, richer
  metrics and Dashboard controls, and keyset/indexed Reader queries improve
  visibility and performance for large libraries.

### Added

- Reader: Save, resume, update, and clear cross-device reading checkpoints.
  **Continue Reading** shows active checkpoints by recency with progress and
  estimated time remaining.
- Reader discovery: Add experimental **Today’s Vibe** story clustering,
  **Related Items**, and local offer/impression/open events.
  Vibe selection and cluster budgets are configurable under `:vibe`.
- Reader: Add **Gems**, an archive rediscovery view with daily resurfacing,
  full-text search, topic/source facets, sorting, and pagination.
- Reader: Add structural article landmarks, edge reading/checkpoint controls,
  viewport-aware Space/mobile double-tap navigation, richer item inspection,
  semantic preview signals, and visible annotation cues throughout list views.
- Reader: Add desktop bulk tag editing for selected Headlines, an Archive item
  action, native image viewing, contextual sort defaults, and restoration of
  the previous list position after returning from an item.
- Bookmark capture: Add an authenticated `POST /api/v1/captures` service with
  per-client bearer tokens, a durable retrying queue, immediate feedback,
  Reader activity, Dashboard recovery controls, and Prometheus queue metrics.
- Config Lab: Add an opt-in, token-protected Dashboard workbench for safely
  testing supported source forms and processors. It provides staged
  SelectorFeed diagnostics, article previews, HTTP traces, structured data
  inspection, and exportable `.llar` configuration.
- Media library: Expose retained podcast downloads through read-only WebDAV,
  organized by source and date, with byte-range/HEAD delivery, subtitles,
  artwork, generated folder covers, and Infuse-compatible NFO sidecars.
- Dashboard and metrics: Replace Threads with an Activity view covering pool
  and throttle saturation, queued and in-flight work, waits, stragglers, and a
  grouped thread census. Export HikariCP, worker, throttle, work-age, and
  schedule-cadence metrics.
- Diagnostics: Add a shared hierarchical Clojure/EDN value inspector used by
  the Dashboard, Reader item dumps, and Config Lab.
- Schedules: Add `:noon`, `:now-and-noon`, `:every-4-hours`,
  `:now-and-every-4-hours`, and `:now-and-every-15-minutes`.
- Sources: Support titleless feed entries such as Bluesky posts, streaming
  playlist URLs, and deterministic network-free demo publications.
- Podcast: Add an **Untag** action that removes the podcast tag while keeping
  the downloaded blob, and redesign the existing download/retention controls.
- Configuration: Add outbound HTTP connection/request/socket timeouts and
  runtime-adjustable limits for source updates and item post-processing.
- Development: Add unit/integration/Kaocha aliases, Node and browser test
  suites, deterministic demo coverage, normalized CI reports, and automated
  Reader/Dashboard screenshots.

### Changed

- Reader: Unify all lists and tools with consistent navigation,
  metadata, actions, failure feedback, mobile layouts, keyboard, dark
  mode.
- Reading state: Replace the `in-progress` tag with explicit checkpoints.
  Saved state and checkpoints independently place non-archived items in the
  Reading Queue; unread, saved, archived, Done, and ordinary item tags now use
  one transition model shared with Fever.
- Reader lists: Keep rows stable after inline actions and reconcile membership
  on deliberate refresh/navigation.
- Reader performance: Add keyset pagination and time-ordered indexes for
  chronological, ranked, and tag views; optimize source subsets, counts,
  full-text search, and concurrent search-index refreshes for large libraries.
- Dashboard: Add searchable/sortable operational tables, cadence-aware source
  health, explicit source fetch modes, mark-source-read, bookmark-to-item links,
  clearer podcast operations, and expanded ranking/rarity diagnostics.
- Scheduling: Refresh search indexes, Reading Queue clusters, and Today’s Vibe
  as independent jobs.
- Update pipeline: Replace nested `pmap` and fixed semaphores with named,
  bounded, observable executors and throttles. Limits follow runtime config;
  updates are single-flight per source and isolate per-source failures.
- Readability and HTTP: Separate passive metadata extraction from hardened
  article rendering, remove iframe/oEmbed and global media-provider lookups,
  apply outbound timeouts consistently, guard redirects and isolated fetches,
  and retain the original feed item if enrichment fails. Readability no longer
  launches `yt-dlp`; podcast-tagged URLs keep the explicit download path.
- Reader media: Use `youtube-nocookie.com` for YouTube previews and apply a
  stricter referrer policy.
- Blob delivery: Share constant-time token validation and conditional,
  cache-aware HEAD/byte-range responses across Reader, Fever, podcast, capture,
  Config Lab, and media endpoints where applicable.
- Podcast/media: Retain richer download metadata, subtitles, thumbnails, and
  artwork; use more compatible video-format fallbacks and improve status/error
  diagnostics.
- Reddit: Move from retired unauthenticated JSON endpoints to the OAuth2 Data
  API with cached client-credentials tokens, synchronized renewal, and
  rate-limit handling. Dynamic score filtering now reuses the fetched listing.
- Docker: Update Compose from PostgreSQL 16 to 18 and move the volume mount to
  `/var/lib/postgresql`.
- Runtime: Apply database migrations before starting web services and
  schedulers, and coordinate graceful shutdown so queued work is cancelled and
  final logs reach stdout.
- Dependencies: Update selected Clojure and Node libraries plus vendored
  Font Awesome and DataTables; DataTables moves from the 3.0 beta to 3.0.1.

### Upgrade notes

- **PostgreSQL 16 to 18 requires a database upgrade.** The official PostgreSQL
  18 image uses a major-version subdirectory, so Compose now mounts
  `/var/lib/postgresql`. An existing 4.0.0 volume contains a PostgreSQL 16
  cluster and will not start under 18 until it is migrated with `pg_upgrade`
  or dumped from PostgreSQL 16 and restored into a fresh PostgreSQL 18 volume.
- **Reading state is migrated.** Existing `in-progress` items become active
  checkpoints. Existing unread, non-archived bookmarks are promoted to saved
  so they remain in the Reading Queue under the unified state model.
- **Readability-sourced items re-import once.** Stricter article-only
  sanitization changes the content used to derive item hashes.
- **Some linkless feed entries re-import once.** Entries with a title but no
  link now hash on their GUID instead of their title.
- **Reddit sources require OAuth2 application credentials.** Configure a Reddit
  script app as `:reddit {:app-id "..." :secret "..." :username "..."}` in
  `credentials.edn`. The old password is unused, and `:random` is no longer a
  supported listing.
- **The WebDAV media library has no application-level authentication.** Bind
  the podcast service to a private interface or loopback address and protect
  `/library` with authentication at the TLS reverse proxy.

## [4.0.0] - 2026-07-11

### Added

- Fever: Fever-compatible API for syncing LLAR with mobile feed readers,
  configured under `:api :fever` with dedicated credentials, port, and
  source-selection tag.
- Fever: Stable feeds and a flat LLAR group for selected sources, with
  incremental and ID-based item retrieval, bounded working sets, unread
  and saved state synchronization, and idempotent read/save actions.
- Fever: Serve content-addressed blobs through the Fever endpoint and
  rewrite stored blob references using its configured public base URL.
- Fever: Reader Reading Queue integration makes saved and in-progress
  items plus unread bookmarks available across all sources. Items from
  sources not otherwise exposed through Fever use a stable synthetic
  Reading Queue feed.
- Dashboard: Documentation tab with generated `.llar` config and
  system configuration reference.
- Configuration docs: Generate the appconfig reference from Clojure specs and
  effective defaults, document configuration sources and API services, and add
  PostgreSQL/HikariCP guidance shared by the dashboard and published docs.
- Reader: Reading Queue tool replaces the old Saved Overview label and
  shows saved items, in-progress items, and unread bookmarks with
  queue-reason badges, queue stats, and queue filters.
- Reader search: user-facing search modes for web-style queries, all
  words, phrase search, and legacy PostgreSQL `tsquery`.
- Reader search: result snippets with highlighted matches, source
  facets, source reset link, timestamps, and inline errors for invalid
  advanced queries.
- Search index migration: `search_index` now stores per-item search
  language, snippet text, and indexed body/description text alongside
  the existing title, author, URL, and NLP-derived terms.

### Changed

- Schedule subsystem: Dashboard can trigger, show last, next runs and
  results.
- Config Engine: Make declarative and integrate documentation.
- Config Engine: Support more runtime-changeable settings.
- Autoread status: include the printable predicate form in scheduler
  results while keeping the executable predicate function out of the
  status map.
- Reader search: default search now uses PostgreSQL
  `websearch_to_tsquery`; raw PostgreSQL query syntax remains available
  through the advanced mode.
- Reader search: ranking now uses cover-density ranking and search
  rows use their indexed language configuration for matching and
  snippets.
- Reader: Add reading time groups to Reading Queue
- Dependencies: Upgrade Clojure, selected Clojure libraries, Node.js
  metadata extraction dependencies, Bootstrap, Font Awesome, IBM Plex,
  and jQuery.
- Reader: Replace the Waypoints-based mark-read-on-view trigger with a
  native IntersectionObserver implementation, keeping the same
  bottom-in-view behavior while removing the Waypoints frontend
  dependency.
- Reader: Blobify preview media during postprocessing so persisted items
  are self-contained before they reach the UI.
- Reader: Show an explicit not-yet-compiled state for the Reading Queue,
  distinct from a successfully compiled empty queue.
- Blob delivery: Share Reader and Fever responses with immutable caching,
  conditional `304 Not Modified` support, validators, content length, and
  MIME-sniffing protection.
- Observability: Bound HTTP metric cardinality with abstract Reader route
  labels, separate item downloads and dumps, and classify Fever traffic by
  semantic calls instead of URL paths.
- Configuration: Enable API services by the presence of their `:port` and
  remove the unused `:enabled` flag from the dashboard and reader config.
- Docker: Shrink the runtime image by installing build tooling only
  transiently and purging it after builds, cleaning apt lists, and adding a
  `.dockerignore`.

### Fixed

- Reader: Fix mark-read-on-view timing and the explicit mark-items-read
  action.
- Podcast: Treat permanent downloader failures as final instead of
  retrying them indefinitely.
- Database: Normalize zoned timestamps to UTC before persistence.

### Security

- Reader: Strip common tracking parameters from item and content URLs,
  apply no-referrer link and response policies, and add a Content Security
  Policy.
- HTTP: Add configurable response-body and blob download size limits,
  enforced while streaming so oversized or decompression-bomb responses are
  rejected without buffering the whole body.
- Fever: Redact the API key and other credentials from request and
  response logs.

## [3.1.0] - 2026-06-21

### Changed

- Silence log4j2 INFO messages on startup
- Prometheus metrics overhaul: Add fine-grained metrics to track the
  source update process. Track postprocessing exceptions
- Dashboard: Load tabs on demand
- Dashboard: Add overview tab

### Fixes

- Repl: Fix repl startup. Broke due to dependency upgrade.
- Prometheus: Set Content-type version

## [3.0.0] - 2026-06-20

### Added

#### Podcast System

LLAR can now turn audio or video sources into a private podcast feed.
It downloads the media and serves a per-source and combined RSS feed.
The feed URL must be public to work with most podcast clients. Tested
with Podcasts on the Apple TV.

Because downloaded media adds up, each source keeps only a
configurable number of recent episodes and automatically deletes older
ones. The dashboard shows how much disk the whole library is using.

- Media download via yt-dlp with automatic subtitle extraction and chapter support
- Count-based episode retention with per-source limits
- Podcast disk usage stats on dashboard

#### Digest Magazines (e-reader)

Instead of reading everything in the browser, you can now mark items
with a :digest tag and have LLAR bundle them into an EPUB magazine
and email them to your e-reader.

- Collect items tagged `:digest` into an EPUB "magazine" and email it
  to an e-reader (tested with Kindle) on a schedule
- Tag-based state machine: `:digest` queues an item, `:digest-issue-N`
  records the issue it was sent in
- Issue-windowed autoread: keep the most recent `:keep-unread-issues`
  issues unread, auto-clear `:unread` on older ones
- Reader shows a `:digest` tag button to queue items, but only when
  the feature is configured
- Each article shows author, source, absolute date and a reading-time
  estimate, with links to the original and back into LLAR (`:api
  :reader :base-url`)
- Cover/TOC page (title, date, article count, grouped contents) and
  chapters grouped by source
- Configured under `:api :digest`; sends via the general mail transport

#### Streaming Channel Source

A new source type built on NewPipeExtractor lets you follow video channels.

#### Ranked Sorting

The reader list no longer has to be strictly newest-first. A new
ranked sort boosts items you've highlighted and items from sources
that post rarely. The boost weights are configurable, and a new
dashboard analytics tab lets you see how the ranking is behaving.

- Reader list sorting by highlight boost and source rarity
- Configurable boost weights via appconfig
- Dashboard ranking analytics tab

#### Annotations

You can highlight and annotate items right in the reader frontend.
Annotations can be exported with the item to Zotero through the Zotero
API, or hand it off via a URL handler such as org-protocol into
org-roam.

#### Export

- Export item + annotations via url handler (e.g org-protocol)
- Export item + annotations to Zotero via Zotero API

#### GitHub Fetcher

You can now add a GitHub repository as a source and follow its activity.

#### Outgoing Email

- Generic outgoing mail transport, used by the digest feature and
  reusable by other features

### Changed

- Dashboard: fetch stats display (fetched/processed/db)
- Reader: podcast tag button, HTML entity replacement with Unicode
- Tags: normalization to lower case
- Postproc: preserve error context in processing pipeline
- Update: classify Rome parse failures as permanent failures
- Docker: expose podcast port 8024, add fonts-noto-color-emoji
- Node.js tooling: removed unused browserify/polyfill packages, cutting
  the dependency tree roughly in half and resolving all known npm
  advisories; upgraded jsdom (26 → 29), metascraper (5.51) and DOMPurify

### Fixes

- Reader: fix HTML escaping
- HTTP: fix retry-later error message, fix version in user-agent
- DB: handle ByteBuffer in prep statements, fix migration version collision
- Dashboard: access frontend-db as value not function
- Podcast: fix propsfile reading, byte-range fix, source-key type mismatch in per-source feeds
- Kaocha: junit test file fix
- Human: force US locale for duration formatting

## [2.0.0] - 2026-02-22

### Added

- Subtitle downloader for video content sources
- Video content display shows both video player and description together.
- Reader focus mode for the headlines list view.
- "Show in focus mode" on the main content list.
- Raw content button for email entries.
- Word-length based reading difficulty heuristic (easy / medium / hard labels).
- Compact headline view redesign.
- IMAP nested multipart message handling.
- Node.js tooling: Mozilla Readability and DOMPurify wrappers (`tools/readability/`,
  `tools/dompurify/`) bundled and built as part of the project.
- Kaocha test runner with coverage (Cloverage) and JUnit XML output.
- Testcontainers-based integration tests against a real PostgreSQL instance.

### Changed

- `sources.data` column type changed from `hstore` to `jsonb`. Migration is automatic on the next start.
- Article extraction engine replaced. Postlight Mercury removed; Mozilla Readability (via
  Node.js) is now used.
- Live feed feature removed: `src/llar/live.clj` and related code deleted (was abandoned anyway).
- Raw bookmark feature removed: bookmark raw-content capture and HTML summary generation removed.
- Hiccup upgraded 1.x → 2.x
- Database layer migrated HugSQL → next.jdbc
- Docker base image updated to java 25; LTS Node.js from NodeSource; yt-dlp;
- Consolidated all GitHub Actions into a single "ci.yml"
- Use newer OpenNLP UD models from Maven JARs

### Fixes

- NLP data removed from item entry JSON. It should not have been there in the first place.
  Database migrations take care of stripping the fields.
- IMAP entry/raw content mixup.
- SAX parser compatibility fix for Java 25
- NLP: Fix broken english noun extraction

## [1.1.0] - 2024-12

### changes not individually documented — see git log

## [1.0.0] - 2024

### initial tagged release

[Unreleased]: https://github.com/irq0/llar/compare/6.0.0...HEAD
[6.0.0]: https://github.com/irq0/llar/compare/5.1.0...6.0.0
[5.1.0]: https://github.com/irq0/llar/compare/5.0.0...5.1.0
[5.0.0]: https://github.com/irq0/llar/compare/4.0.0...5.0.0
[4.0.0]: https://github.com/irq0/llar/compare/3.1.0...4.0.0
[3.1.0]: https://github.com/irq0/llar/compare/3.0.0...3.1.0
[3.0.0]: https://github.com/irq0/llar/compare/2.0.0...3.0.0
[2.0.0]: https://github.com/irq0/llar/compare/1.1.0...2.0.0
[1.1.0]: https://github.com/irq0/llar/compare/1.0.0...1.1.0
[1.0.0]: https://github.com/irq0/llar/releases/tag/1.0.0
