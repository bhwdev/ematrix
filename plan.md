# ematrix — implementation plan

> On approval this file is written to `~/ematrix/plan.md` and work **stops** there; implementation starts
> only from the user-edited version. Items marked **[O#]** are open decisions with a recommended
> default — edit inline.

## Context

ement.el (alphapapa; `~/ement` @ `790aee7`, 0.18-pre, identical to upstream/master, last upstream commit
2025-11-17) has a backlog of 35 open PRs, no E2EE, v2 `/sync` only, and lags `~/elneo` (aard-fi;
matrix-sdk daemon client) on many UI features. ematrix is a hard fork in `~/ematrix` that:

1. merges the open upstream fixes (classification settled with the user, below);
2. integrates a hard fork of `~/ement-e2ee` (@ `21f4b07`, 0.20.0: Rust localhost proxy on
   matrix-sdk-crypto 0.20 + `ement-e2ee.el`) in-tree, always on;
3. reaches feature parity with elneo;
4. adds MSC4186 Simplified Sliding Sync as served by tuwunel.

Sources of the facts below: PR triage via `gh` + `git apply --check` against 790aee7; full read of
ement-e2ee; elneo-vs-ement gap analysis; tuwunel source (`~/tuwunel` @ 4b0d90d97, 2.1.0).

## Settled decisions

| # | Decision |
|---|---|
| D1 | Namespace: `ement-*` → `ematrix-*`, `ement-e2ee-*` → `ematrix-e2ee-*` (files, symbols, faces, groups, buffers, processes, wire markers, paths). |
| D2 | Sync: MSC4186 **unstable** dialect `POST /_matrix/client/unstable/org.matrix.simplified_msc3575/sync` (= ruma `sync_events::v5`; tuwunel `src/api/client/versions.rs:153`, also Synapse ≥1.114). `/v3/sync` fallback when `/versions` lacks the flag. Wire format isolated in a codec layer so stable `/v4/sync` (MSC4186 merged 2026-06-29; no server serves it yet) can be added later. |
| D3 | Fresh git repo; provenance (upstream commits, PR numbers, authors) recorded in commit messages and `NOTES.org`. |
| D4 | E2EE integral: every request goes through the proxy. |
| D5 | One proxy process, many homeservers; client names the upstream per request, validated against a config allowlist. |
| D6 | Unread/highlight counts computed in the proxy (push rules on decrypted events) as an overlay on server counts (tuwunel v5 still returns `unread_notifications`, `src/api/client/sync/v5/rooms.rs:290-338`); sole source for a future v4 codec. |
| D7 | Fixes to merge: see Phase 1 table. Also: user's `origin/perf/misc-optimizations`, user's #356 search-all-rooms, and feature PRs #297 #211 #238 #150 #360 as bases for the matching elneo-parity features. Not merged: `wip/soft-logout`. |

## Open decisions (defaults = recommendation)

- **[O1] Phase order** — default: 0 bootstrap → 1 fixes → 2 rename → 3 E2EE → **4 SSS → 5 elneo parity**
  (SSS before parity: it refactors the sync pipeline and room list that ~15 parity features sit on —
  last-message preview, live re-sort, receipts display, thread receipts — and the proxy needs SSS
  before E2EE UI work layers on it). Alternative: your numbering (parity before SSS).
- **[O2] Fixes before rename** — default: apply upstream PR patches to the verbatim ement import
  *before* the rename (they apply cleanly to 790aee7 and `git am` keeps original authorship), then
  rename. Everything later (feature bases, future upstream fixes) goes through
  `scripts/ement-to-ematrix.sed`.
- **[O3] Minimum Emacs** — default 29.1 (`enable-theme-functions` for #346, `yank-media` for #238;
  ement-e2ee already needs 28.1). CI matrix 29.4 / 30.2 / 31.1.
- **[O4] Versioning** — one version for elisp + proxy binary, starting `0.1.0`; a tag releases both;
  release CI enforces `;; Version:` = `Cargo.toml` = `ematrix-e2ee-binary-version` = tag.
- **[O5] Public home** — default `github.com/bhwdev/ematrix` (installer download URL, README, MELPA recipe).
- **[O6] Migration from ement-e2ee** — default: none; first ematrix login creates a new device, user
  verifies it (SAS) and restores keys from backup. Alternative: a one-shot import command that
  **moves** (never copies — two processes on one Olm store fork ratchets/reuse OTKs) the ement-e2ee
  store, `login.json` and saved session.
- **[O7] Proxy→client event channel** (keys arrived, verification requests/progress, repairs, health) —
  default: proxy-owned top-level field in sync responses (key per [O16]), delivered via the proxy's
  generalized early-return wake-up so sync returns promptly; commands stay on the admin API.
  Alternative: separate admin long-poll stream.
- **[O8] Composer** — default: keep ement's compose buffer, add "dock below room" display action;
  elneo's in-buffer typing area (fights ewoc redisplay, size L) only if wanted.
- **[O9] Read receipts** — default: public `m.read` (ement behaviour) + option for `m.read.private`
  (elneo default).
- **[O10] Media cache** — default: Elisp on-disk cache `~/.cache/ematrix/media/` keyed by mxc+variant
  (plaintext after proxy decryption, mode 0600). Alternative: cache in the proxy.
- **[O11] Org links** — default: `matrix:` URIs (MSC2312) with an optional account qualifier.
  Alternative: elneo-style `ematrix-room:`/`ematrix-event:`/`ematrix-user:`.
- **[O12] Telega-style bare-key history keymap** — default: skip (ement keymap differs by design).
- **[O13] #357 Org link type** — default: rename the global `spoiler` link type to `ematrix-spoiler`.
- **[O14] Device display name** — default `ematrix: USER@HOST`.
- **[O15] Live SSS test server** — default: build `~/tuwunel` from source (see 4.3).
- **[O16] Namespace for proxy-added protocol keys/flags** — default `io.github.bhwdev.ematrix.*`
  (the `unsigned` decryption marker included).

---

## Phase 0 — Bootstrap

1. `git init ~/ematrix`; import trees with `git archive` (no history):
   commit 1 = ement @ 790aee7 verbatim (`git -C ~/ement archive 790aee7 | tar -x -C ~/ematrix`).
   Message records upstream URL + commit.
2. Tooling: keep `makem.sh`/`Makefile`; add `scripts/cargo` wrapper running
   `guix shell rust rust:cargo rust:tools gcc-toolchain pkg-config nss-certs` with
   `SSL_CERT_FILE`/`CARGO_HTTP_CAINFO` set (no cargo on PATH here); Makefile targets
   `test` (ERT), `lint`, `rust-test` (fmt, clippy `-D warnings`, test), `check` (all).
3. Characterization tests before any refactor (ement has 1 ERT test): JSON fixtures of v2 sync
   responses → assert room structs, `new-events`, unread counts, prev-batch, account data after
   `ement--sync-callback`; formatting tests for `ement-room--format-message`. These guard Phases 2–4.

## Phase 1 — Upstream fixes (on ement- names, per [O2])

Mechanics: scratch clone of `~/ement` in `/tmp` (don't touch `~/ement` refs);
`git fetch upstream pull/N/head`; `git format-patch` → `git am` in ematrix (keeps author/date/message);
drop README changelog hunks (conflict in every PR; ematrix writes its own CHANGELOG). Each fix gets a
regression ERT test where feasible.

| Order | Source | Change (file:function) | Handling |
|---|---|---|---|
| 1 | #355 | `ement-macros.el:ement-debug` evaluates args when disabled | as-is |
| 2 | #334 | `ement-room.el:ement-room-scroll-up-mark-read` stale `*Ement Taxy*` name | as-is |
| 3 | #335 | `ement-room--send-typing` sends JSON `null` (continuwuity/tuwunel reject) | as-is (alphapapa's diff) |
| 4 | #344 | `ement-room--format-m.file/m.video/m.audio` nil size/duration errors | as-is |
| 5 | #350 | `ement-room-compose-buffer-string-trimmed` whitespace-only buffer | as-is |
| 6 | #351 | org-export frame pop-up; 2 defcustom `:type`s | as-is |
| 7 | #353 | `ement-notify--room-unread-p` nil counts | as-is |
| 8 | #354 | `ement--update-room-buffers` event-queue leak for bufferless rooms | as-is |
| 9 | #308 | docstring `%o` in `ement-room-message-format-spec` | as-is |
| 10 | closed #359 | room-list Unread column crash on omitted `highlight_count` (tuwunel) | as-is **+** same nil-safety in `ement-lib.el:1580 ement--room-unread-p` |
| 11 | closed #360 | mention detection via `m.mentions`, no HTML substring matches (supersedes #338) | as-is |
| 12 | #314 (core) | #243 session saving: `ement--emptied`, disconnect/write order, events hash re-creation | hand-extract; drop XDG default, `:pred` on ~12 commands, `ement-kill-buffers` change (inverted `connectedp`), sync-message tweak. Ref: Thaodan's `personal_merger` fixup |
| 13 | #151 | `ement--write-sessions` buffer-local `epa-file-encrypt-to` | apply `-C1` after #314; review |
| 14 | #64 | create-room/space prompt shows `:matrix.org` | rewrite using session server *name* (`ement-lib.el:172,205`); after #314 |
| 15 | #193 | room list point jumps to top on refresh (Emacs bug#64911 workaround) | rebase onto `:section-class` change |
| 16 | #346 | stale timestamp colours after theme change | reimplement: recompute `ement-room-list--timestamp-colors` from `enable-theme-functions`, not per revert |
| 17 | #307 | `ement-room--event-body-face` variable-pitch consistency | code only; verify `ement-room-prism 'both`, put prism `:foreground` first if it regresses |
| 18 | #357 | spoilers (render hidden on receive; send via org filter); adds tests | as-is, link type per [O13] |
| 19 | perf branch f24035d | member-face hash lookup; free image data on buffer kill; debounced room-list auto-update (+ option); docstring `+` fix | cherry-pick, drop README hunk |

Not merged: features #358 #317 #309 #294 #200 #69 #63; superseded/moot #338 #47 #37 #235 #112;
docs #242 (Pantalaimon, obsolete with in-tree E2EE) #162; `wip/*` branches. Feature-base PRs
(#297 #211 #238 #150 #360-as-mentions) and #356 are used in Phase 5.

## Phase 2 — Rename to ematrix

- `scripts/ement-to-ematrix.sed` (kept in-tree, reused for later upstream patches), ordered longest
  first: `ement-e2ee`→`ematrix-e2ee`, `/_ement`→`/_ematrix`,
  `\<ement-`→`ematrix-`, feature/group `ement`→`ematrix`, user strings `Ement`→`Ematrix`,
  buffer names `*Ement …*`; file renames `ement*.el`→`ematrix*.el`, diff headers too.
- Defaults: `ematrix-sessions-file` `~/.cache/ematrix.el`; device display name per [O14]; SSO
  process name; bookmarks handler names; `persist-defvar` names.
- Keep FSF copyright on ement-derived files, add fork copyright line; README "Forked from ement.el
  (alphapapa) at 790aee7"; not eligible for GNU ELPA (FSF assignment) — distribute via MELPA/package-vc.
- Audit: `grep -rniw 'ement'` with an allowlist (attribution, history); byte-compile clean; tests green.

## Phase 3 — E2EE in-tree

### 3.1 Import + layout
```
ematrix/
  ematrix*.el, ematrix-e2ee.el      ; elisp at root (package.el/MELPA convention)
  e2ee/{Cargo.toml,Cargo.lock,src/,tests/,config.example.toml}   ; crate `ematrix-e2ee`
  tests/{ematrix-tests.el,ematrix-e2ee-tests.el}                 ; ERT (no clash with e2ee/tests)
  .github/workflows/{elisp.yml,rust.yml,release.yml}
```
Commit = ement-e2ee @ 21f4b07 verbatim into `e2ee/` + `ematrix-e2ee.el`, then rename commit covering
every coupling point (crate/binary name and `CARGO_PKG_NAME` check `admin/mod.rs:36` ↔ el:827; clap
name `main.rs:30` ↔ `--parse-version` el:251; log target; `~/.config/ematrix-e2ee/`,
`~/.local/share/ematrix-e2ee/`; HMAC message `secret.rs:75` ↔ el:799; `/_ematrix` admin prefix
`routes.rs:84-89` ↔ el:822; `unsigned.ement_e2ee` marker (new key per [O16]) in
decrypt/repair/diagnose ↔ el:1186;
user-facing `ctl` hints; `EMATRIX_E2EE_TEST_PROGRAM`; buffers/processes; release URL; CI).
`.elpaignore` excludes `e2ee/`.

### 3.2 Integral routing (replace advice with direct code)
- `ematrix-server` keeps the **real** `uri-prefix`; new connection-level proxy URL. `ematrix-api`
  always targets the proxy and sends `X-Ematrix-Homeserver: <uri-prefix>`. Removes
  `ement-e2ee-accounts`, `--routed-p`, `--unroute`, the `aset` slot writes (el:1101,1127), the
  `ement-connect` advice (el:1248) and `info`-based URL guessing.
- **HTTP paths bypassing `ement-api`** must also go via the proxy (media decryption):
  `ement--mxc-to-url` (`ement-lib.el:1355`) builds homeserver URLs used by plain `plz` calls for avatars
  (`ement.el:944-957`), `ement-lib.el:1819-1823`, and room images (`ement-room.el:5441-5467`, incl. the
  unauthenticated-media fallback). Replace with one `ematrix--media-request` helper (authenticated
  `/_matrix/client/v1/media/*` via proxy + homeserver header). `.well-known` discovery (`ement.el:479`)
  and the SSO listener stay direct.
- `ematrix-connect` → `ematrix-e2ee--ensure` (start/adopt/verify proxy), register homeserver via
  admin API, then login/sync. Stop on last disconnect. Supervision as-is (backoff, adopt watchdog);
  add a mode-line health glyph (elneo model, `elneo-room-bar.el:1640-1696`).
- Advice on `ement--event-replaces-p` → edit `ematrix--event-replaces-p` (`ement-lib.el:1267`) with the
  spec rules (same sender/type, no state key, has `m.new_content`, not edit-of-edit, encrypted original
  only takes encrypted edit).
- Sync retry: treat 502/503/504 and curl 7 (proxy restarting) as retryable with backoff; drop
  `--resume-syncs`. Proxy maps transient internal failures to 503, not 500 (a 500 stops ement's loop,
  `ement.el:527-545`).
- Replace "encrypted rooms unsupported" room header (`ement-room.el:2787-2792`); UTD face.

### 3.3 Proxy changes
- **First**: classify `POST …/org.matrix.simplified_msc3575/sync` (and `/v4/sync`) and answer 404
  `M_UNRECOGNIZED` until Phase 4 — today it is Passthrough, which would let the client ack and lose
  to-device room keys (`routes.rs:93`, `proxy/mod.rs:194-197`).
- Multi-homeserver (D5): config `homeservers` allowlist; sessions keyed by (homeserver, token);
  header-selected upstream; unknown → 400; admin `POST /_ematrix/homeservers` (admin-token auth) used by
  `ematrix-connect`; `setup` no longer requires a homeserver; legacy tokenless media download picks a
  session on the matching homeserver (today: any session, `proxy/mod.rs:286`).
- Safety gaps that integral mode makes load-bearing: TTL + pre-send recheck for the
  "room unencrypted" negative cache (`rooms.rs:110-112`); process `rooms.invite`; key sharing to
  invited members when history visibility allows; thumbnail route decryption (`routes.rs:355-362`,
  needed for video previews/thumbnails).
- Unread/highlight overlay (D6) — designed in Phase 4 (shared with SSS).

### 3.4 Install/build/release
- Binary sources: in-tree `cargo install --locked --path <pkg-dir>/e2ee` (fix the
  `Cargo.toml`-next-to-`.el` assumption, el:466-486), release download (`SHA256SUMS`, musl
  x86_64/aarch64, aarch64-darwin) from [O5], or `ematrix-e2ee` on `exec-path`.
- CI: merge ement `test.yml` + e2ee `ci.yml`/`release.yml`; ERT jobs consume the Rust job's debug binary.

## Phase 4 — Simplified Sliding Sync (MSC4186, tuwunel dialect)

### 4.0 Dialect facts (tuwunel 2.1.0 source = ground truth)
- `POST …/unstable/org.matrix.simplified_msc3575/sync`; `pos`, `timeout`, `set_presence` in the **query**;
  `conn_id` in the body (stable id, ≤16 chars). `timeout` ignored without `pos`.
- Request: `lists.<name>{ranges:[[a,b]], required_state:[[type,key]], timeline_limit, filters?}`
  (send explicit `[[0,N]]`; empty `ranges` = all rooms is tuwunel-only); `room_subscriptions.<id>`;
  state keys `$LAZY`, `$ME`, `*`; `timeline_limit` ≤ 100.
- Stickiness (`service/sync/mod.rs:572-810`): lists merged by name; **subscriptions, `to_device`, `e2ee`
  are replaced every request** (resend in full); account_data/receipts/typing fields sticky.
- Response room: `initial`, `membership` (tuwunel-only), `name`, `avatar`, `is_dm`, `heroes[]`,
  `required_state` (delta after first delivery), `invite_state`, `timeline[]`, `prev_batch` (valid
  `/messages` token), `limited`, `num_live`, `bump_stamp` (**stream count, not a timestamp**),
  `joined_count`, `invited_count`, unread counts (nested or flat — codec accepts both).
  `lists.<name>.count`, no `ops`. Leaves only for rooms already sent on this connection.
- Extensions: `to_device{next_batch,events}` acked by `since` independently of `pos`;
  `e2ee{device_lists,device_one_time_keys_count,device_unused_fallback_key_types}` (`device_lists` only
  when `pos` set); `account_data{global,rooms}`; `receipts.rooms.<id>` / `typing.rooms.<id>` full events.
- `M_UNKNOWN_POS` (400) on unknown/invalid `pos`; replaying an older `pos` is legal; no `pos` = reset;
  connections persist server-side without expiry.
- Tolerate tuwunel gaps (`docs/development/compliance/msc.md`): no `expanded_timeline` (raising
  `timeline_limit` never backfills → use `/messages`), no StateStubs, e2ee `left` misses departures/bans,
  receipts initial gaps, account_data first-enable gap (enable on the first request).

### 4.1 Proxy (Rust) — lands first
1. **Safety fix (do in Phase 3)**: classify the SSS path (and `POST /v4/sync`); until the handler exists
   answer 404 `M_UNRECOGNIZED` — today it falls to Passthrough and the client would ack/lose room keys.
   Intercept `GET /versions`: add a proxy capability flag only when the SSS handler is active.
2. `Route::SlidingSync{dialect}` → new `crypto/sss.rs` mirroring `sync.rs:117-197`, on
   `serde_json::Value` (typed ruma structs drop tuwunel-only fields).
3. **Proxy owns to-device**: strip client `to_device`/`e2ee`; inject `to_device{enabled,since,limit:100}`
   + `e2ee{enabled}` every request; token in a small sqlite table keyed (homeserver,user,device) (pattern:
   `MediaKeyCache`, `media.rs:39-54`), advanced only after `receive_sync_changes` succeeds; strip both
   extensions from the response. Survives Emacs restarts; acks decoupled from `pos`.
4. OlmMachine feed from `extensions.e2ee` (absent counts → `receive_sync_changes_msc4186`); on pos-less
   requests `mark_all_tracked_users_as_dirty()` (no `device_lists` without `pos`).
5. Request rewrite: append (stable order, deduped — avoids tuwunel config-hash churn)
   `m.room.encryption`, `m.room.history_visibility`, `m.room.create`, `m.room.power_levels`,
   `m.room.member $ME` to every list/subscription `required_state`.
6. Response rewrite: per room `scan_state_events` over `required_state` + timeline state, membership →
   `note_joined/left`, decrypt `timeline` in place. Negative "unencrypted" cache gets a 5-min TTL;
   member cache invalidated on any `device_lists.changed/left`, TTL 60 s under SSS.
7. Late-key repairs in-band as minimal synthetic room entries (flagged); early return echoes the client's
   `pos` (replay is legal). Generalize the repair wake-up into "pending client updates" (also used for
   count corrections and the [O7] event channel).
8. **Counts overlay (D6)**: normalize to nested `unread_notifications`; server values kept under a
   proxy-namespaced key with `source`/`exact`. Unencrypted rooms: server counts. Encrypted rooms: per-room
   context cache (`m.room.create` → power-level rules, `$ME` displayname, `joined_count`), ruleset from
   `m.push_rules` account data, ring of ~200 events evaluated with `Ruleset::get_actions` (envelope vs
   decrypted view); read anchor = own receipt → own last event → inference from server count →
   `m.fully_read`; bounded `/messages` backfill (≤2×50) when the anchor is outside the ring, else
   approximate (`exact:false`).
9. Fake homeserver (`testutil.rs`): SSS endpoint with per-(user,device,conn_id) connections, cursors,
   `M_UNKNOWN_POS`, to-device ack by `since`, e2ee section, counts; `/versions` `unstable_features`.

### 4.2 Client (elisp)
1. **Refactor first, v3 behaviour unchanged** (guarded by Phase 0 characterization tests):
   split `ematrix--push-joined-room-events` (`ement.el:676-795`) into `--room-for-id` (+ hash index;
   today O(n²) `cl-find-if`), `--push-invite-state`, `--update-room-summary`, `--push-room-account-data`,
   `--push-state-and-timeline` (`:dedup` against `session-events`), `--push-ephemeral`,
   `--set-unread-notifications` (only when present), `--maybe-fill-gap`.
2. `ematrix-api`: allow `:version nil`; `ematrix-sync-protocol` defcustom `auto|sss|v3`; `auto` probes
   `/versions` and uses SSS only if both the server flag and the proxy capability are present; 404 /
   `M_UNRECOGNIZED` → v3 for that session. Single dispatch point `ematrix--sync`.
3. `ematrix-sss-codec.el` (only dialect-aware code; `cl-defgeneric` on codec `unstable`, later `v4`):
   `encode-request`, `decode-response` → normalized plist (`:pos :list-counts :rooms :account-data
   :receipts :typing`), `decode-room` (derives membership when absent, e.g. Synapse).
4. `ematrix-sss.el`: session slot `ematrix-sss` (`pos`, `conn-id`, `codec`, `range-end`, subscriptions).
   Nothing new persisted (proxy owns to-device; each connect is an initial sync).
   Request: one list `all` `[[0,9999]]` (widened on `count`), `timeline_limit 1`, elneo `required_state`
   set (name, avatar, topic, canonical_alias, encryption, create, tombstone, pinned_events, power_levels,
   bridge types `*`, space child/parent, member `$LAZY`+`$ME`, history_visibility); optional small first
   window for fast paint; subscriptions per open buffer `timeline_limit 20`; extensions
   `account_data` (from request 1), `receipts`/`typing` scoped to subscriptions; never to_device/e2ee.
5. Mapping: latest-ts from event timestamps (not `bump_stamp`, kept in room local slot); server `name` as
   display-name fallback after canonical alias (`ement-lib.el:1534-1539`); heroes → summary + displaynames;
   `num_live` → only live events notify (new `ematrix--event-live-p`, checked in `ement-notify.el:185`) —
   no notification flood on reset/new rooms; prev-batch set on first sight/`initial`, not tied to
   `has-synced-p`; leave/ban/invite/knock handling; account data for unknown rooms ignored.
6. Subscriptions: subscribe in `ement-room--buffer` (`ement-room.el:2763-2779`), unsubscribe in its kill
   hook; debounce 0.2 s, interrupt the long-poll and re-request with the same `pos`; then backfill the
   recorded gap via `/messages`. `ement-room-retro-to-token` (`ement-room.el:1974-2037`) gets an optional
   `to` and stops at the first already-known event.
7. Initial-sync semantics: `has-synced-p` + `ematrix-after-initial-sync-hook` once
   `range-end+1 >= lists.all.count`.
8. Retry: 429/502/503/504, curl 28/7 → same `pos` with backoff; `M_UNKNOWN_POS` → drop `pos`, keep room
   structs, re-sync with dedup; 401 `M_UNKNOWN_TOKEN` → stop; 404 → v3.

### 4.3 Order and verification
1. Proxy safety/capability fix (Phase 3) → 2. client refactor (fixture tests before/after) →
3+4. proxy SSS handler + fake HS (Rust e2e: room key over SSS to-device decrypts timeline; client never
sees to_device; token survives proxy restart; repair-only answers keep `pos`; `M_UNKNOWN_POS` passthrough;
negative-cache TTL forces encrypted send) → 5. client SSS + codec (ERT on recorded fixtures: initial,
limited delta, leave/kick/ban, invite, extensions-only, `M_UNKNOWN_POS`, repair-only, both count shapes;
request-builder snapshots; `cl-letf` on `ematrix-api` for interrupt/reset/retry/fallback) →
6. subscriptions + gaps → 7. extensions → 8. counts overlay (encrypted mention highlights; read elsewhere
clears) → 9. Synapse as second target → later v4 codec (counts from proxy anchors only).
- Fixture recorder: `ematrix-sss-record-directory` writes scrubbed raw bodies.
- **Live test server [O15]**: default build `~/tuwunel` from source in `guix shell rust rust:cargo
  clang-toolchain cmake pkg-config` (`--no-default-features` + minimal set; no Guix package exists);
  alternatives: release static musl binary (own empty dir) or rootless podman image. Config
  `server_name=localhost`, token registration, federation off. Topology: ematrix (2 sessions) →
  proxy → tuwunel. Second target: Guix `synapse` 1.140.0 or the Complement image.
- **[O16] Protocol namespace** for proxy-added keys/flags (capability flag, counts marker, synthetic
  repair flag, event channel): default `io.github.bhwdev.ematrix.*`.

## Phase 5 — elneo parity

Ported code keeps attribution (elneo authors from git log; 7 elneo files are GPL-3-or-later, 7 have no
header → GPLv3 via COPYING; compatible either way; ask elneo author to confirm "or later").
Work packages in dependency order; size S/M/L vs ement's ewoc architecture; **P** = needs proxy support.

- **5A Sending** — per-room persistent drafts (`persist`); light-markup→HTML send filter; draft
  preview; `ematrix-send-region-as-code`; yank-fontify (faces→HTML spans, M); plain-text for bridged
  rooms (`m.bridge`/`uk.half-shot.bridge`); `@` mention popup + `@room`; intentional mentions
  `m.mentions` incl. edits' `m.new_content` (base #360); **local echo** with ⏱/✗, retry/remove, txn-id
  match on `unsigned.transaction_id` (M; proxy keeps it); offline send gate (proxy + sync health);
  edit-previous own message (key ≠ M-p); forward message (reuse `file` object enc→enc; P for enc→plain);
  polls MSC3381 create/vote/end/tally (M); pin/unpin (`m.room.pinned_events`); encrypted DM / create-room
  encryption option (`initial_state`); multi-attachment `[image: PATH]` tags (M); DnD → draft tags and
  dired picker (base #238 via Thaodan's rebase 0b22214).
- **5B Display** — HTML-body images/custom emotes (M); reply quote built from the fetched parent event,
  no fallback sent (MSC2781; base #150 rewritten, M, P for encrypted parents); reaction counts/own-face/mxc
  reactions; edit history popup (`/relations/…/m.replace`); redaction reveal + log; others' read receipts
  (fill `ement-event-receipts`); **trust marks** (P: proxy adds per-event `sender_trust`, `sender_device`,
  `session_id` snapshot; re-render on verification finished, M); thread marker + tint; UTD re-render on
  "keys arrived" (P); copy-URL key; matrix.to user/space links with `via`; `m.location`; `m.sticker`;
  per-buffer toggles with C-u global (avatars, HTML, images, trust).
- **5C Media** — disk cache [O10] (M); thumbnails via `/_matrix/client/v1/media/thumbnail` (P for
  `thumbnail_file`); video preview ▶; voice messages: waveform + external player (MSC3245/MSC1767, M);
  captions (MSC2530); `image-convert` fallback for unsupported formats; image viewer n/p/zoom/[n/total]
  (M; P: decrypt each page in E2EE rooms); avatar viewer; open externally; shrink before send (M);
  width/height/duration on upload; Tramp uploads.
- **5D Threads** — thread buffer derived from room mode (`/v1/rooms/{id}/relations/{root}/m.thread`,
  M/L); send in thread with reply fallback; main-buffer reply into thread; attachments in threads;
  thread-aware receipts (MSC3771); **beyond elneo**: thread list (`/v1/rooms/{id}/threads`).
- **5E Room list** — per-row live update (with SSS deltas, M); interactive sort/filter (account, DM,
  name); last-message preview (SSS `timeline_limit 1`); narrow rail view (M); glyphs (mention, muted, DM,
  upgraded, invite, space); invites: decline/ignore/accept-and-leave-old; next-with-mentions; mark read
  at point; J/N/K/i keys; options transient + header buttons; mouse policy; space page pagination +
  `via`; mode-line unread/mention counts + proxy health.
- **5F Room management** — room overview with action buttons (M); kick/ban/unban/report (base #297);
  set `m.room.name`; set room avatar; power-level gating of actions; pinned list with jump; receipts
  list; upgrade links both ways, refuse send to replaced room; join with `via`.
- **5G Account** — server logout (+ proxy drops store); forget profile; account page (displayname,
  avatar; base #211); device list + delete (UIA password); connection-health view.
- **5H Notifications** — alert.el backend (optional); skip when room visible; `m.mentions`-aware muted
  rooms; clear alerts on own receipts from other devices; private receipts option [O9]; mark read as
  point moves.
- **5I Verification / E2EE UI** (all P) — SAS emoji buffer (incoming + outgoing; replaces comint
  `ctl verify`); auto cross-signing setup at first login; recovery enable/restore/rotate/disable with
  typed confirmation; one-time "untrusted session" offer; session status view (cross-signing, backup,
  devices, pending requests); "Verify: ACCOUNT" row in room list. Uses [O7] channel.
- **5J Integrations** — Org links [O11] + org-capture; dired send/auto-target; `send-buffer-file`;
  image-dired send; open media cache in dired.
- **5K Misc** — screenshot/anon render filter in `ematrix-room--format-message` (M);
  `ematrix-room-diagnose`; #356 search all rooms (rebased/renamed).
- Keep (ement ahead of elneo): SSO, directory, notifications buffers, typing, occur, read markers,
  tags, MSC3015 name override, ignore, spaces editing, emotes, org compose, layout spec, prism,
  coalesced member events, bookmarks, raw event view, grouped room list, image scaling.

## Verification

- Every commit: `make check` = byte-compile (no warnings), checkdoc, package-lint, ERT;
  `scripts/cargo fmt --check && clippy -D warnings && test` in `e2ee/`.
- Phase 1: per-fix regression tests (#350 whitespace, #344 nil size, #359/#353 nil counts, #355
  macroexpansion, #335 JSON encoding, #360 mentions).
- Phase 2: rename audit grep; characterization tests unchanged except names.
- Phase 3: Rust unit + `e2e_tests.rs` + `tests/process.rs`; ERT real-proxy lifecycle tests with
  `EMATRIX_E2EE_TEST_PROGRAM=e2ee/target/debug/ematrix-e2ee`; Complement (rootless Podman rig in
  `~/.cache/ement-complement`, rebuilt for the renamed binary) `MODE=proxy` vs `baseline` — no new
  failures vs ement-e2ee 0.20.0.
- Phase 4/5: see Phase 4 testing; manual end-to-end in a throwaway Emacs (emacs-mcp `bhw-test` daemon,
  never the live session) against a test account, cross-checked with Element: encrypted send/receive,
  verification, threads, media, room list.

## Risks

- MSC4186 unstable is still moving; tuwunel's own compliance table lists gaps (no
  `expanded_timeline`/StateStubs, e2ee `left` misses departures, receipts initial gaps).
- To-device ownership: spec text (MSC4538) forbids `/v3/sync` + to-device extension concurrently on one
  device — the v3↔SSS fallback switch must be per device, never concurrent.
- Scope: Phase 5 is ~90 features; estimate dominated by 5A local echo, 5B trust/replies, 5C media,
  5D threads, 5I verification.
- Later upstream ement fixes need sed translation; drift grows with refactors.
