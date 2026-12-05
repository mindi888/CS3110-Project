open Recipebook

let rec run recipes =
  Display.welcome ();
  let answers = Display.final_answers () in
  let filtered = Scoring.filter answers recipes in
  let weights = Scoring.init_weights 5 5 5 in
  let ranked = Scoring.rank weights answers filtered in
  Display.show_scored_recipes ranked;
  if Display.ask_restart () then run recipes

let () =
  Display.welcome ();
  run (Recipe.load_all "data")
