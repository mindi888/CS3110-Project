# CS 3110 Project — Team 10 (out of 10)

<h2><img src="public/images/logo.png" alt="Dishcovery logo" height="40" align="absmiddle"> Dishcovery</h2>

Dishcovery is a recipe recommender website featuring 81 different recipes where it recommends 6 recipes based off a questionaire on allergies, dietary restrictions, occasions, cooking time, and amount of servings. 
Users can scale servings, save recipes and view each recipes in detail on the web page.

## Team Members

- Alicia He (ah2445)
- Claire Yan (cky28)
- Daisy Yin (sy866)
- Jennifer Wu (xjw2)
- Mindi Hu (mh2637)

## Screenshots

| Login | Home | Questionnaire |
| :---: | :---: | :---: |
| <img src="screenshots/login.png" width="300"> | <img src="screenshots/home.png" width="300"> | <img src="screenshots/question.png" width="300"> |
| Enter a username to load/save preferences | Start the recipe search | One of the six questions |

| Results | Recipe | Saved recipes |
| :---: | :---: | :---: |
| <img src="screenshots/results.png" width="300"> | <img src="screenshots/recipe.png" width="300"> | <img src="screenshots/saved.png" width="300"> |
| Top 6 recipes ranked by match score | Ingredients and directions | Recipes the user saved |


## Installing Instructions
Required packages for installing and details of running the program are in the document: **INSTALL.md** 

In short after instaling packages and dune build:

```sh
eval $(opam env)
dune build
```

Then run all aspects of the project in one terminal by using : 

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
Then enter username and enjoy! 

**NOTE**: If you run the backend using this method, stop it before running it again:
```sh
jobs
kill %1
```
If you run the backend normally in its own terminal, use Ctrl+C to stop it.

## Credit
Recipes that are pulled from the web are cited with a url link under the tag `source`.
AI usage is detailed in MS3 Report.
