## Running the App

Run every command from the project root.

Supported: macOS and Linux (Windows through WSL), OCaml 5.3.0. Tested on macOS with OCaml 5.3.0.

### Install Packages/dependencies 

To run the backend and start the recipebook, create a fresh OPAM switch and install the needed packages with

```sh
# Linux / WSL
sudo apt update
sudo apt install -y libsqlite3-dev
# macOS
brew install sqlite pkg-config

opam switch create dishcovery 5.3.0
eval $(opam env --switch=dishcovery)
opam install dream yojson lwt sqlite3 js_of_ocaml js_of_ocaml-ppx batteries ounit2
```
Note: the install takes a while (it installs over 100 packages, since `dream` depends on many others). Answer `Y` when opam asks to continue.

### Commands to build app
```sh
eval $(opam env)
dune build
```
### Run the tests
```sh
dune test
```
All tests should pass.
### Running Backend 
In one terminal window, enter: 

```sh
dune exec bin/server.exe
```
Leave that terminal running and open a new terminal window to start the website. Make sure to keep this terminal running while using the website. The users.db database should create itself automatically when the backend starts. 

### Open the frontend 
Use the terminal you installed the packages in (it is not running the backend), or open a new terminal window. If you open a new one, `cd` into the project folder first. Then run: 

**macOs** 
```sh
open _build/default/public/index.html 
```
**Linux** 
```sh
xdg-open _build/default/public/index.html   
```
**Windows(WSL)** 
``` sh
explorer.exe "$(wslpath -w _build/default/public/index.html)"  
```

The backend must be running (it listens on Dream's default port, 8080).

Example to try:

1. Type a username, for example `camel`, and continue.
2. Answer the questions: flavor **Sweet**, allergens **None of these**, restrictions **None of these**, time **Under 1 hour**, servings **4**, occasion **Party**.
3. You should see a ranked list of the top 6 matching recipes, each with a score and an explanation. Open a recipe to see its ingredients scaled to 4 servings and its directions.
4. Reload the page and log in as `camel` again. Your saved preferences should be loaded.

## Running Everything in one terminal:
To run everything in one terminal, enter:

**macOs** 
```sh
dune exec bin/server.exe &
open _build/default/public/index.html 
```
**Linux** 
```sh
dune exec bin/server.exe &
dg-open _build/default/public/index.html  
```
**Windows(WSL)** 
``` sh
dune exec bin/server.exe &
explorer.exe "$(wslpath -w _build/default/public/index.html)"  
```
This will start the backend in the background and open the frontend at the same time 

NOTE: If you run the backend using this method, stop it before running it again:
```sh
jobs
kill %1
```
If you run the backend normally in its own terminal, use Ctrl+C to stop it.

## Cleanup

When you are done, you can delete the OPAM switch (and every package installed in it) with:
```sh
opam switch remove dishcovery
```

## Installation check on a fresh clone and fresh OPAM switch

- Tester (not the author): Alicia He
- Operating system: Windows 11
- OCaml version: 5.3.0
