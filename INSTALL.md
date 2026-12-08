# Installing Camillion

These steps take you from a clean machine to a running game. Run every
command in a terminal.

## Supported platforms

| Platform | Status |
|---|---|
| macOS on Apple Silicon | **Tested** |
| macOS on Intel | Should work with the same steps, not tested by us |
| Linux (Ubuntu / Debian) | Should work; package names are below, not tested by us |
| Windows | Use WSL2 (Ubuntu), then follow the Linux steps |

**OCaml version:** 5.0 or newer is required. We tested with:

- macOS 26.6 on Apple Silicon (arm64)
- opam 2.5.2
- OCaml 5.3.0
- dune 3.24.2

You need [opam](https://opam.ocaml.org/doc/Install.html) and `git`
installed before you start.

## 1. Get the code

Unzip `source.zip` and open a terminal in the folder it creates (the one that
holds `Makefile` and `dune-project`). Or clone the repository:

```sh
git clone https://github.com/hdave07/Camillion.git
cd Camillion
```

## 2. Create a fresh opam switch

A separate switch keeps this project's packages apart from your other
OCaml work.

```sh
opam switch create camillion 5.3.0
eval $(opam env --switch=camillion --set-switch)
```

Check that it worked: `ocaml -version` should print `5.3.0`.

Every time you open a new terminal, run `eval $(opam env --switch=camillion --set-switch)` again
(or `opam switch camillion` followed by `eval $(opam env)`).

## 3. Install system libraries

The web server library (Dream) needs some C libraries.

**macOS** (with [Homebrew](https://brew.sh)):

```sh
brew install gmp libev pkgconf openssl@3
export PKG_CONFIG_PATH="$(brew --prefix openssl@3)/lib/pkgconfig"
```

Install `openssl@3` by name, and run the `export` line in the same terminal
before moving to step 4. Homebrew's plain `openssl` is now version 4, which the OCaml
`ssl` package doesn't support. With version 4, the tests stop with
`Invalid_argument("Failed to set protocol version")`.

**Ubuntu / Debian / WSL2:**

```sh
sudo apt update
sudo apt install -y build-essential pkg-config libgmp-dev libev-dev libssl-dev
```

## 4. Install the OCaml packages

From the `Camillion` folder:

```sh
opam install . --deps-only --with-test -y
```

This reads `camillion.opam` and installs dune, yojson, lwt, dream,
js_of_ocaml, cohttp-lwt-unix, lambdasoup, ounit2 and the rest. Please note that it can take 10 to 20 minutes the first time.

## 5. Build

```sh
make
```

(`make` runs `dune build`.) It builds the core library, the server, the
browser JavaScript, the scraper and the tests. No output means successful build.

## 6. Run the tests

```sh
make test
```

You should see a line of dots, one per test, ending with something like:

```
Ran: 509 tests in: 3.70 seconds.
OK
```

## 7. Which directory to run from

**Always run commands from the repo root** (the `Camillion` folder that
holds `Makefile` and `dune-project`). The server reads the question bank from
`data/bank/` and serves the page from `web/static/` using paths relative to
where you start it. From any other folder it stops with
`Cannot open data/bank (run from the repo root)`.

## 8. To Try it

Start the server:

```sh
make serve
```

It prints:

```
Loaded 50 prompts from data/bank and saved answer counts from data/answers.json.
Running at http://localhost:8080
Type Ctrl+C to stop
```

(The exact counts change as the question bank grows.)

Open **http://localhost:8080** in a browser. You should see the start screen.
Press start to play a round of 7 prompts. You have 25 seconds per prompt to
type an answer. A rarer valid answer adds more balloons and lifts the camel
higher.

You can also call the server directly. Leave it running and open a second
terminal in the same folder:

```sh
curl -X POST -d '{"prompt_id":"wiki-elements","text":"aluminum","elapsed_seconds":4.2}' localhost:8080/api/answer
```

Expected: the misspelling still matches the element **Aluminium**:

```
{"result":"match","answer":"Aluminium","tier":"sand","balloons":1,"miles":4}
```

The tier, balloons and miles can differ, because tiers are recomputed daily
from how often players give each answer.

```sh
curl -X POST -d '{"prompt_id":"wiki-europe","text":"Atlantis","elapsed_seconds":3}' localhost:8080/api/answer
```

Expected: no match, because Atlantis is not a European country:

```
{"result":"no_match"}
```

Stop the server with `Ctrl+C`.

## Optional: rebuild the question bank

```sh
make scrape
```

This needs an internet connection. It downloads the Wikipedia pages listed in
`scraper/config.ml` (cached in `data/raw/` after the first run) and rewrites
`data/bank/scraped.json`. You don't need it to play, because the bank is
already committed.

## Troubleshooting

| Problem | Fix |
|---|---|
| `Library "dream" not found` / `Unbound module` | The switch isn't active in this terminal. Run `eval $(opam env --switch=camillion --set-switch)`. |
| `opam install` fails on `conf-gmp`, `conf-libev`, `conf-libssl` or `conf-pkg-config` | A system library is missing. Redo step 3. |
| `Cannot open data/bank (run from the repo root)` | `cd` into the `Camillion` folder and run `make serve` again. |
| macOS: `make` or `opam install` crashes with `Segmentation fault` | This can happen when Xcode is newer than macOS. Delete the switch and create it again with `opam switch remove camillion`, then `ac_cv_func_pipe2=no opam switch create camillion 5.3.0`. Then redo steps 4 to 6. |
| `make test` stops with `Invalid_argument("Failed to set protocol version")` | `ssl` was built against OpenSSL 4. Run the two macOS commands in step 3, then `opam reinstall ssl -y` and `make test` again. |
| `Address already in use` | Something else is on port 8080. Stop it (maybe an earlier `make serve`) and try again. |

## Installation check

A teammate (Teju Vijay) other than the instructions’ author (Harini Dave) followed these instructions on a fresh clone and a fresh opam switch:

- **Tester:** Teju Vijay
- **Operating system:** macOS 26.6.2 on Apple Silicon (arm64)
- **OCaml version:** 5.3.0
- **Date:** December 7, 2026
