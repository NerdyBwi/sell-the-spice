# Installing Sell the Spice

Sell the Spice is played in the terminal. It supports macOS, Linux, and Windows (via WSL) and needs:

- OCaml 5.3, installed with opam
- dune 3.24 or newer
- OUnit2 (only to run the tests)

No extra system dependencies (beyond `opam`), external data files, assets, or external services are required. Everything needed to build and run the game is included in the repository and submitted ZIP.

## 1. Get the code

Unzip the submitted code, or clone the repository:

```bash
git clone [https://github.com/NerdyBwi/sell-the-spice.git](https://github.com/NerdyBwi/sell-the-spice.git)
cd sell-the-spice
```

All the commands below run from this folder (`sell-the-spice/`).

## 2. Create a fresh OPAM switch and install dependencies

Create and activate a fresh OPAM switch with OCaml 5.3.0:

```bash
opam update
opam switch create sell-the-spice 5.3.0
eval $(opam env)
```

Then install the OCaml dependencies:

```bash
opam install . --deps-only --with-test
```

This installs dune and OUnit2 from the project's opam file. Installing them by name does the same thing:

```bash
opam install dune ounit2
```

## 3. Build

```bash
dune build
```

## 4. Play

```bash
dune exec bin/main.exe
```

The game asks for a seed (press Enter for a random one) and your merchant's name. To skip the seed prompt, pass a seed after `--`:

```bash
dune exec bin/main.exe -- 42
```

The seed is printed when the game starts, so you can replay the same run later. During the game, type the number of a menu option and press Enter.

### Example run

From `sell-the-spice/`, start a deterministic run:

```bash
dune exec bin/main.exe -- 42
```

1. When prompted for your merchant's name, enter `Camel Guy`. While pressing `Enter` to continue whenever prompted, you should see the welcome banner, seed `42`, your starting stats, and the opening shop displaying 6 numbered items with their buy/sell prices.
2. Enter `1` (and `1` again when prompted to confirm) to purchase an item. Your gold should decrease and the item is added to your deck or goods inventory. Enter `0` to exit the shop and enter the first combat stage.
3. In combat, you should see your health/attack, the enemy's health/block/intent, your remaining energy, turn count, and your numbered hand of cards.
4. Enter `1` to select the first card and inspect its attributes, then enter `1` again to play it (or `2` to cancel). Your energy should drop by the card's cost and its effect should apply to the enemy or your stats.
5. Enter `0` to end your turn. The enemy resolves its displayed intent, your energy and hand refresh, and Turn 2 begins.

## 5. Run the tests

```bash
dune test
```
All OUnit2 tests should compile and pass.

## 6. Installation check

Verified on a fresh clone and a fresh OPAM switch by a teammate other than the author of these instructions:

- **Tester:** `Brian Chen (bc544)`
- **Operating System:** `MacOS 27.2.1`
- **OCaml Version:** `5.3.0`
- **Result:** `Built, passed dune test, and completed the example run`