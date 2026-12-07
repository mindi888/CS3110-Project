## Running the App

### Install Packages/dependencies 

To run the backend and start the recipebook, install the needed packages with

```sh
sudo apt update
sudo apt install -y libsqlite3-dev
opam install dream yojson lwt sqlite3 js_of_ocaml js_of_ocaml-ppx batteries
```
### Commands to build app
```sh
eval $(opam env)
dune build
```
### Running Backend 
In one terminal window, enter: 

```sh
dune exec bin/server.exe
```
Leave that terminal running and open a new terminal window to start the website. Make sure to keep this terminal running while using the website. The users.db database should create itself automatically when the backend starts. 

### Open the frontend 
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

Type in a username, and click the buttons to continue and get your recipes!

## Running Everything in one terminal:
To run everything in one terminal, enter:
**macOs** 
```sh
    dune exec bin/server.exe &
    open _build/default/public/index.html #macOs
```
**Linux** 
```sh
    dune exec bin/server.exe &
    dg-open _build/default/public/index.html   # Linux
```
**Windows(WSL)** 
``` sh
    dune exec bin/server.exe &
    explorer.exe "$(wslpath -w _build/default/public/index.html)"   # Windows (WSL)
```
This will start the backend in the background and open the frontend at the same time 

NOTE: If you run the backend using this method, stop it before running it again:
```sh
    jobs
    kill %1
```
If you run the backend normally in its own terminal, use Ctrl+C to stop it.