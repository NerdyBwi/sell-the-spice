# Installing Sell the Spice

Sell the Spice is played in the terminal. It needs:

- OCaml 5.3, installed with opam
- dune 3.24 or newer
- OUnit2 (only to run the tests)

## 1. Set up OCaml

If you have already followed the CS 3110 install instructions, your OCaml switch is ready, so skip to step 2.

Otherwise, [install opam](https://opam.ocaml.org/doc/Install.html), then create a switch for the game:

```bash
opam init
opam switch create sell-the-spice 5.3.0
eval $(opam env)
```

## 2. Get the code

Unzip the submitted code, or clone the repository:

```bash
git clone https://github.com/NerdyBwi/sell-the-spice.git
cd sell-the-spice
```

All the commands below run from this folder.

## 3. Install the dependencies

```bash
opam install . --deps-only --with-test
```

This installs dune and OUnit2 from the project's opam file. Installing them by name does the same thing:

```bash
opam install dune ounit2
```

## 4. Build

```bash
dune build
```

## 5. Play

```bash
dune exec bin/main.exe
```

The game asks for a seed (press Enter for a random one) and your merchant's name. To skip the seed prompt, pass a seed after `--`:

```bash
dune exec bin/main.exe -- 42
```

The seed is printed when the game starts, so you can replay the same run later. During the game, type the number of a menu option and press Enter.

## 6. Run the tests

```bash
dune test
```
