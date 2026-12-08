# Camillion Architecture Guide

All the decisions have been reviewed in detail and agreed upon by the team and all
decisions have been then used to create this architecture guide with the assistance of generative AI.
This document was used as an internal standard guide when approaching any task assigned.

Internal guide for the O'Camillion team. It explains what lives where, who owns it, and how the pieces connect.

> **Status:** this describes the final MS3 version of the project.

---

## 1. Overview

Camillion is a daily trivia game inspired by Krillion: **the rarest valid answer wins.** The player's camel starts on the sand. Each correct answer adds balloons, and rarer answers add more balloons and lift the camel higher (4 to 100 miles).

Each day everyone gets the same round of 7 prompts. The player has 25 seconds to answer each one. The server matches the answer (allowing typos, accents and alternate names) and scores it by its rarity tier. After the round, a results screen shows the total miles, a copyable emoji share row, and a "New challenge" button for a different round. The start screen also lets the player replay a past day or a specific seed. The answer bank is partly scraped from Wikipedia and partly written by hand.

---

## 2. Data flow

```
OFFLINE BUILD STEP (runs before the game; never at runtime)
┌──────────────────────────┐     ┌───────────────────────────┐     ┌──────────────────┐
│ Wikipedia scraper        │ ──▶ │ Answer bank files         │ ──▶ │ Loader           │
│ scraper/                 │     │ data/bank/scraped.json    │     │ src/bank.ml      │
│ Harini · answers,        │     │ data/bank/handwritten.json│     │ Roma · validates │
│ aliases, page-view tiers │     │ Roma · format             │     └────────┬─────────┘
└──────────────────────────┘     └───────────────────────────┘              │
RUNTIME (one round on localhost, one answer at a time)                      ▼
┌──────────────────────────┐     ┌───────────────────────────┐     ┌──────────────────┐
│ Browser UI               │ ◀─▶ │ Dream server              │ ◀── │ Service          │
│ web/main.ml              │     │ server/main.ml            │     │ src/service.ml   │
│ Meira · countdown, scene │     │ Teju · 2 endpoints        │     │ Teju · rounds,   │
│ src/present.ml (display) │     │ src/api.ml (messages)     │     │ judging, retier  │
└──────────────────────────┘     └─────────────┬─────────────┘     └────────┬─────────┘
                                               │                            │ uses
                                               ▼                            ▼
                                 ┌───────────────────────────┐     ┌──────────────────────┐
                                 │ Answer counts             │     │ Engine · Normalizer  │
                                 │ src/answer_store.ml       │     │ Matcher · Scoring    │
                                 │ saved in data/answers.json│ ──▶ │ Rarity (daily retier)│
                                 └───────────────────────────┘     └──────────────────────┘
```

**One answer, step by step:**
1. At startup, the server reads `data/bank/*.json` and passes the parsed JSON to `Bank`, which validates it and reports malformed entries. Scraped answers already carry starting tiers from their Wikipedia page views. The server also loads the saved answer counts from `data/answers.json` (not committed) and sets each prompt's tiers with `Service.retier`.
2. The browser calls `GET /api/round?seed=<n>`. `Service` asks `Engine` for seven prompts picked with that seed, never two on the same topic, and the server returns them. The browser sends the date for the daily round, or a nine-digit seed for a "New challenge".
3. The player types an answer. The browser sends the raw text and the seconds taken to `POST /api/answer`.
4. `Service` runs `Normalizer` and then `Matcher` against that prompt's answers and aliases. The match gives a `Tier`.
5. `Scoring` applies the 25-second limit and turns the tier into balloons and miles. The server returns the answer, tier, balloons and miles.
6. If the answer matched in time, the server counts it in `Answer_store` and saves the counts. On the first request of each new day, `Service.retier` recomputes every prompt's tiers from the counts with `Rarity`, so tiers change at most once a day.
7. The browser uses `Present` to pick the camel's height, sky color and zone, animates the camel, and after the last prompt shows the results screen.

---

## 3. Directory map

| Path | What it is | Owner (primary / secondary) | Allowed dependencies |
|---|---|---|---|
| `dune-project`, `camillion.opam` | Build config. The `.opam` file is **generated** from `dune-project`, so don't edit it by hand | Saranya / Teju | — |
| `Makefile` | Shortcuts: `build test fmt serve scrape clean` | Saranya / Teju | — |
| `.ocamlformat` | Formatter config (ocamlformat 0.29.0) | Saranya / Teju | — |
| `src/` | Core library `camillion`: all game logic | see module guide | **yojson only.** No Unix, no network, no file IO: this code must also compile to JavaScript |
| `server/` | Dream server: the 2 endpoints and static files; loads the bank and saves answer counts to `data/answers.json` | Teju / Meira | camillion, dream, lwt, yojson, unix |
| `web/` | Browser front end, compiled to JS (`_build/default/web/main.bc.js`) | Meira / Saranya | camillion, js_of_ocaml, js_of_ocaml-lwt, js_of_ocaml-ppx, lwt, yojson |
| `web/static/` | `index.html`, `style.css`, the SVG sprites and the pixel font (with its license, `OFL.txt`), served by the server | Meira / Saranya | — |
| `scraper/` | Offline Wikipedia scraper that writes `data/bank/scraped.json` (see below) | Harini / Roma | camillion, lwt, cohttp-lwt-unix, lambdasoup, yojson |
| `data/bank/handwritten.json` | Hand-written prompts (21) | Roma / Harini | — |
| `data/bank/scraped.json` | Scraper output: prompts from Wikipedia lists (29) | Harini / Roma | — |
| `data/raw/` | Scraper download cache (gitignored) | Harini | — |
| `test/` | OUnit tests, one `test_<module>.ml` per area. They run one at a time (`-runner sequential` in `test/dune`), because the scraper tests use Lwt, which can hang when OUnit forks parallel test processes | each module's owner | camillion, scraper, ounit2 |
| `_coverage/` | Generated bisect_ppx coverage report (HTML) | everyone | — |
| `docs/` | This guide | everyone | — |

**Why there are two bank files:** Harini's scraper and Roma's hand-written prompts never edit the same file, so they can't cause merge conflicts. Both use the same format, and the loader reads every `.json` in `data/bank/`.

**Scraper files (`scraper/`):**

| File | What it does |
|---|---|
| `config.ml` | Which prompts to scrape and which Wikipedia page each one's answers come from |
| `fetch.ml` | HTTP downloads with a disk cache in `data/raw/` and retries on rate limits |
| `parse.ml` | Turns a list page's HTML into candidate answers (pure) |
| `wiki_api.ml` | Asks Wikipedia's API for each answer's real title and redirects |
| `alias.ml` | Picks which redirects become an answer's aliases |
| `views.ml` | Fetches page views and turns them into starting tiers with `Rarity` |
| `main.ml` | Runs the steps above for every prompt and writes `scraped.json` |

---

## 4. Module guide (`src/`)

Inside the library, modules refer to each other directly (`Tier`, `Bank`, …). Code outside `src/` uses `Camillion.Tier`, `Camillion.Bank`, and so on.

| Module | Owner | Responsibility | Used by | Tests |
|---|---|---|---|---|
| `Tier` | shared | The 6 tiers and their miles (see §5) | everyone | through `test_engine.ml`, `test_service.ml`, `test_present.ml` |
| `Api` | Teju / Meira | Endpoint request and response types and their JSON conversion | server, web | `test/test_api.ml` |
| `Service` | Teju / Meira | What the two endpoints do, without Dream: build a round from the bank, judge an answer, recompute tiers from answer counts | server | `test/test_service.ml` |
| `Answer_store` | Teju / Meira | How many times each accepted answer was given, per prompt; JSON to save and load it | server, service | `test/test_answer_store.ml` |
| `Bank` | Roma / Harini | Bank types; validate the JSON and report malformed entries | server, service | `test/test_bank.ml`; `test/test_bank_audit.ml` checks every real bank answer is accepted |
| `Normalizer` | Teju / Meira | Case, accents, punctuation, plurals | matcher, bank, service, scraper | `test/test_matcher.ml` |
| `Matcher` | Teju / Meira | Normalized input plus aliases plus typo tolerance → matched answer or tier | service, scraper (alias) | `test/test_matcher.ml` |
| `Engine` | Saranya / Teju | Pick a round's prompts from the bank with a seed; game state; countdown rule | service, web | `test/test_engine.ml` |
| `Scoring` | Saranya / Teju | Tier → balloons and miles; a timeout adds 0 | service, engine, present, web | `test/test_engine.ml`, `test/test_service.ml` |
| `Rarity` | Roma / Harini | Blend player answer counts with a starting estimate (Wikipedia page views or bank tiers) and rank answers into tiers | service, scraper | `test/test_rarity.ml` |
| `Present` | Meira / Saranya | Display logic for the browser: tier labels, emoji share row, camel height, sky color, zone names | web | `test/test_present.ml` |

Every `.ml` has a matching `.mli`. **Write the `.mli` first**, with comments on each function, so whoever uses your module knows what to call.

---

## 5. Shared contracts

These are the agreements that let people work in parallel. **Before changing any of them, message the team channel and get agreement** (team contract → "Review and integration").

### 5.1 Tiers (`src/tier.mli`)

| Tier | Miles | Balloons | Meaning |
|---|---|---|---|
| Sand | 4 | 1 | A common answer given by most |
| Breeze | 8 | 2 | Common, but not the first thought |
| Updraft | 16 | 3 | Uncommon |
| Jet Stream | 32 | 4 | Obscure |
| One in a Camillion | 64 | 5 | A super rare answer |
| Interstellar | 100 | 6 | The very rarest answers for the prompt (the rarest 5%) |

A wrong or timed-out answer adds 0 miles and 0 balloons.

### 5.2 Endpoints (`src/api.mli`)

| Route | Request | Response |
|---|---|---|
| `GET /api/round` | Optional `?seed=<int>`; without it, today's date (e.g. `20261203`) is the seed | `{"prompts": [{"id": "wiki-africa", "text": "Name a country in Africa"}, ...]}` |
| `POST /api/answer` | `{"prompt_id": ..., "text": "<raw player input>", "elapsed_seconds": <number>}` | `{"result": "match", "answer": "Chad", "tier": "updraft", "balloons": 3, "miles": 16}`, `{"result": "no_match"}`, or `{"result": "timed_out"}` |

- `elapsed_seconds` is measured by the browser from when the prompt appeared. An answer at 25 seconds or later gets `timed_out`, even if it would have matched.
- Tier names in responses are `sand`, `breeze`, `updraft`, `jet_stream`, `one_in_a_camillion`, `interstellar`.
- Errors: HTTP 400 for bad JSON, a missing or mistyped field, or a negative or non-finite time; HTTP 404 for an unknown `prompt_id`. Both send `{"error": "<message>"}`.
- Seeds: a day's seed is its date as eight digits (`20261204`); a "New challenge" seed is always nine digits, so the two never collide.

The server also serves `/` (`web/static/index.html`), `/static/**` (`web/static/`), and `/main.js` (`_build/default/web/main.bc.js`).

### 5.3 Bank file format (`src/bank.mli`)

Each bank file is a JSON list of prompts. Each prompt has an `id`, the prompt `text`, and its `answers`. Each answer has a `canonical` name, a list of `aliases` (other names that count as the same answer) and a starting `tier`:

```json
[
  {
    "id": "fruit",
    "text": "Name a fruit",
    "answers": [
      { "canonical": "Apple", "aliases": [], "tier": "Sand" },
      { "canonical": "Banana", "aliases": [], "tier": "Sand" }
    ]
  }
]
```

- `tier` is one of `Sand`, `Breeze`, `Updraft`, `JetStream`, `OneInACamillion`, `Interstellar`.
- The loader reports, and skips, a prompt with an empty id or text, an answer with a missing field or unknown tier, an empty name or alias, names within one answer that normalize to the same text, and prompt ids repeated across files.
- `test/test_bank_audit.ml` also requires every prompt in the real bank to have at least 15 answers, every answer and alias to be accepted as itself, and no two answers in a prompt to normalize to the same text.

---

## 6. How to

### Setup (once per machine)
Follow [INSTALL.md](../INSTALL.md) at the repo root.

### Everyday commands
| Command | What it does |
|---|---|
| `make` / `dune build` | Build everything (library, server, web JS, scraper, tests) |
| `make test` / `dune test` | Run OUnit tests |
| `make fmt` | Auto-format all OCaml and dune files |
| `make serve` | Start the Dream server, then open `http://localhost:8080` |
| `make scrape` | Run the offline scraper |
| `dune test --force --instrument-with bisect_ppx && bisect-ppx-report html` | Regenerate the coverage report in `_coverage/` |

Run commands from the **repo root**, because the server and scraper read `data/` and `web/static/` using relative paths.

### Adding a module to the core library
1. Create `src/foo.mli` and `src/foo.ml`. No dune change is needed, since dune picks up every module in `src/`.
2. Keep it pure (§3). If it needs files or the network, the IO goes in `server/` or `scraper/` instead.
3. Create `test/test_foo.ml` with `let suite = "foo" >::: [ ... ]` and add it to the runner in `test/main.ml`.

### Adding a dependency
Add it to `depends` in `dune-project` **and** to the `libraries` of the relevant `dune` file, then run `dune build`, which regenerates `camillion.opam`. Tell the team so they can run `opam install . --deps-only`.

---

## 7. Workflow

- `main` always builds. Never commit directly to `main` after the scaffold.
- Branch per task: `<netid>/<topic>`
- Before opening a PR, run `make fmt && dune build && dune test`.
- Open a PR. The **secondary owner** of that area reviews it (team contract).
- After merging, run the full test suite on `main`.
- Changes to anything in §5 need a team-channel message first.
- AI-assisted code must be explainable by its author. Cite substantial AI-generated code in the PR description.

---

## 8. Features beyond the MS2 slice

The full proposal included features that weren't part of the MS2 slice. This list records where each one went and whether it was built.

| Feature | Where | Owner | Status |
|---|---|---|---|
| Rarity blending: player answer counts + a starting estimate (~10 imaginary responses) | `src/rarity.ml` | Roma | **Done.** Tiers are recomputed once a day, not hourly. |
| Page views → starting tiers for scraped answers | `scraper/views.ml` (uses `Rarity`) | Harini / Roma | **Done.** |
| Aliases from Wikipedia redirects | `scraper/wiki_api.ml`, `scraper/alias.ml` | Harini | **Done.** |
| Submission store (how often each answer is given) and tier recompute | `src/answer_store.ml`, `Service.retier`; counts saved in `data/answers.json` | Teju | **Done.** A prompt keeps its bank tiers until it has 20 accepted answers. |
| Daily snapshot of tiers, so scoring stays stable for the day | `server/` | Teju | **Done.** Tiers are recomputed at startup and on the first request of a new day. |
| "New challenge" button, share row, results screen, play a past day or seed | `web/`, `src/present.ml` | Meira | **Done.** |
| Streaks, play history, highest flights | `src/engine.ml` or new `src/history.ml` | Saranya | Not built. |
| Avoid-recent-prompts list passed into the round engine, so consecutive days repeat fewer prompts | `src/engine.ml` | Saranya | Not built. |
