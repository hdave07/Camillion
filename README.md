# 🐪 O' Camillion 🐪

Authors:
- Meira Chenicheri (mc3227)
- Roma Rangaswamy (rr829)
- Saranya Pammi (sp2654)
- Teju Vijay (tv95)
- Harini Dave (hsd43)

Camillion is a daily trivia game inspired by [Krillion](https://krillion.io/) in which the rarest valid answer to a prompt wins. Players type an answer to each prompt within 25 seconds. Each answer's rarity tier adds balloons that lift the player's camel to a higher altitude. 

## Setup (once per machine)

Requires OCaml 5.0 and opam.

```sh
brew install gmp libev pkgconf            # macOS system libraries for Dream
eval $(opam env)
opam install . --deps-only --with-test    # OCaml dependencies
```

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
- Each day's round is picked by the round engine with the date as its seed, so
  everyone gets the same prompts that day.
- `data/bank/scraped.json` holds four prompts from Wikipedia (chemical
  elements, African countries, European countries, Beatles songs). Its answers
  have no alternate names yet and all use the placeholder tier `Sand`.
- Every answer accepted in time is counted and saved in `data/answers.json`
  (not committed). Once a day, each prompt with at least 20 recorded answers
  gets new tiers from those counts, so answers many players give become
  common and score less.
- Balloon counts are placeholders (1 for Sand up to 6 for Interstellar) until
  they're added to the scoring module.
- `make play` (the terminal version in `bin/`) is not implemented yet.

The **[docs/ARCHITECTURE.md](docs/ARCHITECTURE.md)** file contains our the project layout,
team member responsibilities, and the team workflow.
