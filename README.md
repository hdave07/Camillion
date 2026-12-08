# 🐪 Camillion 🐪

Authors:
- Meira Chenicheri (mc3227)
- Roma Rangaswamy (rr829)
- Saranya Pammi (sp2654)
- Teju Vijay (tv95)
- Harini Dave (hsd43)

Camillion is a daily trivia game inspired by [Krillion](https://krillion.io/) in which the rarest valid answer to a prompt wins. Players type an answer to each prompt within 25 seconds. Each answer's rarity tier adds balloons that lift the player's camel to a higher altitude. 

## Setup (once per machine)

See **[INSTALL.md](INSTALL.md)** for supported platforms, creating an opam
switch, system libraries, installing the OCaml packages, and a first example
to try.

## Build and test

Run every command from the repo root.

```sh
make          # build everything (dune build)
make test     # run all OUnit tests (dune test)
```

## Play in the browser

```sh
make serve
```

Then open **http://localhost:8080**. Upon opening, you will see a start screen, then a round of 7 prompts with a 25-second countdown. You can stop the server with `Ctrl+C`.

## To test the server directly

With `make serve` running, in a second terminal:

```sh
curl localhost:8080/api/round                 # today's 7 prompts
curl "localhost:8080/api/round?seed=42"       # the round for another seed
curl -X POST -d '{"prompt_id":"wiki-elements","text":"aluminum","elapsed_seconds":4.2}' localhost:8080/api/answer   # match: Aluminium (typo/spelling)
curl -X POST -d '{"prompt_id":"wiki-africa","text":"cote d ivoire","elapsed_seconds":6}' localhost:8080/api/answer    # match: Côte d'Ivoire (accents)
curl -X POST -d '{"prompt_id":"wiki-beatles","text":"Hey Jude","elapsed_seconds":26}' localhost:8080/api/answer      # timed_out (past 25 s)
curl -X POST -d '{"prompt_id":"wiki-europe","text":"Atlantis","elapsed_seconds":3}' localhost:8080/api/answer        # no_match
```

## To rebuild the question bank from Wikipedia (optional)

```sh
make scrape
```

This downloads the Wikipedia list pages in `scraper/config.ml` (cached in
`data/raw/` after the first run) and rewrites `data/bank/scraped.json`.

## Current status

- The server loads every `.json` file in `data/bank/` through the bank loader
  at startup, printing any malformed entries, and refuses to start if no valid
  prompts load. Run it from the repo root.
- The bank holds 50 prompts: 29 scraped from Wikipedia lists
  (`data/bank/scraped.json`) and 21 written by hand
  (`data/bank/handwritten.json`). Every prompt has at least 15 valid answers,
  and many answers have alternate names (aliases).
- Scraped answers get their starting tier from their Wikipedia page views:
  an answer whose article is viewed less starts in a rarer tier.
- Each day's round is picked by the round engine with the date as its seed, so
  everyone gets the same prompts that day. The start screen also lets you play
  a past day or a specific seed.
- Each tier adds balloons (1 for Sand up to 6 for Interstellar) and miles (4
  for Sand up to 100 for Interstellar). A wrong or timed-out answer adds none.
- Every answer accepted in time is counted and saved in `data/answers.json`
  (not committed). Once a day, each prompt with at least 20 recorded answers
  gets new tiers from those counts, so answers many players give become
  common and score less. The counts belong to the server they were recorded
  on, so each copy of the game learns only from its own players.
- After a round, the results screen shows your total miles, a copyable emoji
  share row, and a "New challenge" button that starts a different round.

## Test coverage

The `_coverage/` folder holds an HTML test-coverage report made with
bisect_ppx. To regenerate it from the repo root:

```sh
dune test --force --instrument-with bisect_ppx && bisect-ppx-report html
```

**Note on GitHub's language bar:** it shows most of this repository as HTML.
That HTML is only the generated coverage report in `_coverage/`; the project
itself is written in OCaml.

The **[docs/ARCHITECTURE.md](docs/ARCHITECTURE.md)** file contains the project layout,
team member responsibilities, and the team workflow.
