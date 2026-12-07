## Installing and Running Dishcovery 

**Run every command from the project root**, the folder that contains
`dune-project` and this file. The server creates `users.db` in the folder it is
started from, so starting it anywhere else gives you an empty database.

## Supported setups
- **Operating systems:** macOS, Ubuntu/Debian Linux, Windows through WSL 2 (Ubuntu)
- **OCaml:** 5.x
- **Dune:** 3.24 or later (installed in step 3)
- **Tested setup:** <author's OS>, OCaml <version>, opam <version>

## Getting the code 

- Unzip the submission and move it into desired folder
- Run any terminal calls within this folder

All recipe data (`data/*.json`) and photos (`public/images/`) are included.
Nothing else needs to be downloaded. No external sources are used.

## Installing dependencies 

**macOS** (assumes homebrew is installed):
```sh
brew install pkg-config sqlite libev openssl
```

**Linux / Windows (WSL):**
```sh
sudo apt update
sudo apt install -y pkg-config libsqlite3-dev libev-dev libssl-dev
```
If `opam install` in step 3 says a system package is missing and offers to
install it, type **Y**.

## Create a Fresh OPAM Switch and instal OCaml pakages

**OPAM Swith**
```sh
opam update
opam switch create dishcovery 5.2.0
eval $(opam env --switch=dishcovery)
opam install . --deps-only --with-test -y
```
This installs every package listed in `recipebook.opam`.

**NOTE**
To install the same packages by name instead, run:
```sh
opam install dune dream yojson sqlite3 batteries js_of_ocaml js_of_ocaml-ppx ounit2 -y
```

If you open a new terminal window later, run `eval $(opam env --switch=dishcovery)` in it before any `dune` command.

## Running the tests
```sh
dune test
```
If tests have all passed, the terminal should display:
.........                             
Ran: 9 tests in: 0.01 seconds.
OK
...................................  
Ran: 35 tests in: 0.11 seconds.
OK
.                                    
Ran: 1 tests in: 0.11 seconds.
OK
..................                   
Ran: 18 tests in: 0.11 seconds.
OK
...............................................
Ran: 47 tests in: 0.11 seconds.
OK


## Commands to build and run app

To build the project:
```sh
eval $(opam env)
dune build
```
### 1. Running Backend 
In one terminal window, enter: 

```sh
dune exec bin/server.exe
```
Leave that terminal running and open a new terminal window to start the website. Make sure to keep this terminal running while using the website. The users.db database should create itself automatically when the backend starts. 

### 2.Open the frontend 
In a new terminal window, run: 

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

### 3. (Optional) Running Everything in one terminal:
To run everything in one terminal, enter:
**macOs** 
```sh
dune exec bin/server.exe &
open _build/default/public/index.html 
```
**Linux** 
```sh
dune exec bin/server.exe &
xdg-open _build/default/public/index.html  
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

### Common Issue: Address already in use 
The frontend always connects to `http://localhost:8080`. If an old server is
still running, the new one can't start. Find it and stop it:
```sh
kill $(lsof -t -i :8080)
```
## TESTING
### 7. Example of Running the project 
1. Start the backend and open the frontend as shown above .
2. Entered the username `_ and continue.
3. Answer the questionnaire:
   - Flavor: Savory
   - Allergens: None
   - Dietary restrictions: Vegetarian
   - Cooking time: Under 30 minutes
   - Servings: 2
   - Occasion: Dinner 

   **Expected:** 6 recommended recipes with photos, none with meat.
4. Click a recipe and change the servings from 2 to 4.
   **Expected:** the ingredient amounts double.
5. Save the recipe. Reload the page and log in as `grader` again.
   **Expected:** the recipe appears under saved recipes, and your answers can
   be reloaded, because both are stored in `users.db`.

To start over with no users, stop the server and delete `users.db` from the
project root.

### Tested by

| Tester | Operating system | OCaml version (`ocaml -version`) | Date |
|--------|------------------|----------------------------------|------|
| <teammate name> | <e.g. Ubuntu 24.04 on WSL 2> | <e.g. 5.2.0> | <date> |
