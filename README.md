# CS 3110 Project — Team 10 (out of 10)

## Dishcovery
A webpage application that recommends 6 recipes based off a questionaire on
allergies, dietary restrictions, occasions, cooking time, and amount of servings. 
Users can scale servings, save recipes and view each recipes in detail on the web page

## Team Members

- Mindi Hu (mh2637)
- Jennifer Wu (xjw2)
- Daisy Yin (sy866)
- Claire Yan (cky28)
- Alicia He (ah2445)

## Installing Instructions
Required packages for installing and running the program in the document **INSTALL.md** 

In short after instaling packages and dune build:

```sh
eval $(opam env)
dune build
```

Run all aspect of the project in one terminal by using : 

**macOs** 
```sh
    dune exec bin/server.exe &
    open _build/default/public/index.html #macOs
```
**Linux** 
```sh
    dune exec bin/server.exe &
    xdg-open _build/default/public/index.html   # Linux
```
**Windows(WSL)** 
``` sh
    dune exec bin/server.exe &
    explorer.exe "$(wslpath -w _build/default/public/index.html)"   # Windows (WSL)
```

This will start the backend in the background and open the frontend at the same time
Then enter username and enjoy! 

NOTE: If you run the backend using this method, stop it before running it again:
```sh
    jobs
    kill %1
```
If you run the backend normally in its own terminal, use Ctrl+C to stop it.

## Credit
Recipes that are pulled from the web are cited with a url link under the tag `source`
AI usage is detailed in MS3 Report 