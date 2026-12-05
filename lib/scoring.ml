(** Filters and scores lists of recipes based on user's criteria *)

type scored_recipe = {
  recipe : Recipe.recipe;
  score : int;
  reason : string;
}
(** Type representation of a scored recipe, which contains a recipe, its score,
    and an explanation for its score. *)

type filter_type =
  | IncludesAll
  | ExcludesAll
      (** The type of filtering performed by the meets_criteria helper method.
          Not exposed to clients. *)

type score_weights = {
  flavor_weight : int;
  cook_time_weight : int;
  occasion_weight : int;
}
(** Type representation of the user's chosen category weights, in which each
    scoring category is given an "importance" rating between 0-10, which acts as
    the category's weight in score calculation. For example, scoring a recipe
    with a weighting scheme where flavor_weight = 4, cook_time_weight = 10, and
    occasion_weight = 1 will produce the overall score (4 * flavor_score + 10 *
    cook_time_score + 1 * occasion_score)/(4 + 10 + 15), given the recipe's
    scores in each category. *)

(** [meets_criteria filt_type rec_criter criteria] returns true if a single
    recipe's [rec_criter] [filt_type] ("includes all" or "excludes all") of the
    criteria listed in [criteria] *)
let rec meets_criteria filt_type rec_criter = function
  | [] -> true
  | restrict :: rest -> (
      let found = List.mem restrict rec_criter in
      match filt_type with
      | IncludesAll -> found && meets_criteria filt_type rec_criter rest
      | ExcludesAll -> (not found) && meets_criteria filt_type rec_criter rest)

(** [filter_allergens allergens recipes] removes all recipes in [recipes] that
    contain one or more of the allergens in the provided [allergens] *)
let rec filter_allergens allergens = function
  | [] -> []
  | recipe :: rest ->
      if meets_criteria ExcludesAll (Recipe.get_allergens recipe) allergens then
        recipe :: filter_allergens allergens rest
      else filter_allergens allergens rest

(** [filter_restricts restricts recipes] removes all recipes in [recipes] that
    do not meet all of the restrictions in [restricts] *)
let rec filter_restricts restricts = function
  | [] -> []
  | recipe :: rest ->
      if meets_criteria IncludesAll (Recipe.get_restrict recipe) restricts then
        recipe :: filter_restricts restricts rest
      else filter_restricts restricts rest

(** [filter responses recipes] removes all recipes in [recipes] that contain at
    least one of the allergens in [responses] or fail to meet all of the
    restrictions outlined in [responses] *)
let filter responses recipes =
  let no_allergens =
    filter_allergens (Answers.get_allergens responses) recipes
  in
  filter_restricts (Answers.get_restrict responses) no_allergens

(** [score_flavor resp_flavor rec_flavor] compares [resp_flavor] and
    [rec_flavor], returning a numerical score and reason for the score. *)
let score_flavor resp_flavor rec_flavor =
  match (resp_flavor, rec_flavor) with
  | None, _ -> (0.0, "No flavor preference specified")
  | Some Recipe.Sweet, Recipe.Sweet -> (100.0, "Sweet")
  | Some Recipe.Savory, Recipe.Savory -> (100.0, "Savory")
  | Some Recipe.Sweet, Recipe.Savory | Some Recipe.Savory, Recipe.Sweet ->
      (0.0, "Does not match flavor preference")

(** [score_time_adv resp_time rec_time] compares [resp_time] and [rec_time],
    returning a numerical score between 0 to 1.5 inclusive and a reason for the
    score. Recipes that meet or go below [resp_time] are automatically awarded 1
    point, while recipes that fail to meet it are given 0 points. Bonus points
    (up to 0.5) are awarded to recipes that meet the criteria depending on how
    fast their cook times are. *)
let score_time_adv resp_time rec_time =
  if resp_time = max_int then (0.0, "No time preference specified")
  else if rec_time <= resp_time then
    let score_bonus =
      50.0 *. float_of_int (resp_time - rec_time) /. float_of_int resp_time
    in
    ( 100.0 +. score_bonus,
      Printf.sprintf "Finishes cooking in %d minutes" rec_time )
  else (0.0, Printf.sprintf "Cook time over %d minutes" resp_time)

(* (** [score_time resp_time rec_time] compares [resp_time] and [rec_time],
   returning a numerical score and reason for the score. *) let score_time
   resp_time rec_time = if rec_time <= resp_time then (100.0, Printf.sprintf
   "Cook time under %d minutes" resp_time) else (0.0, Printf.sprintf "Cook time
   over %d minutes" resp_time) *)

let get_occasion_str = function
  | Recipe.Dessert -> "dessert"
  | Recipe.Breakfast -> "breakfast"
  | Recipe.Dinner -> "dinner"
  | Recipe.Lunch -> "lunch"
  | Recipe.Snack -> "snack"
  | Recipe.Party -> "party"
  | Recipe.SideDish -> "side dish"

(** [score_occ resp_occ rec_occ] compares [resp_occ] and [rec_occ], returning a
    numerical score of 0 if the requested occasions are not found in [rec_occ]
    and a score of 100 if at least one of the requested occasions are found in
    [rec_occ], and a reason for the score*)
let score_occ resp_occ rec_occ =
  match resp_occ with
  | [] -> (0.0, "No occasions specified")
  | _ :: _ -> (
      (* Filter out the occasions in [rec_occ] that match the requested
         occasions in [resp_occ]. *)
      let match_list =
        List.filter_map
          (fun occ ->
            if List.mem occ rec_occ then Some (get_occasion_str occ) else None)
          resp_occ
      in
      match match_list with
      | [] -> (0.0, "Does not meet specified occasions")
      | _ :: _ ->
          let full_reason = "Works for " ^ String.concat ", " match_list in
          (100.0, full_reason))

(** [score_and_explain responses recipe] tabulates the score for a single
    [recipe] against the user's [responses], returning a scored_recipe with the
    recipe and scoring information. Excluding bonus points for cook time, the
    highest possible score is 100, and the lowest possible score is 0. *)
let score_and_explain weights responses recipe =
  (* Get subscores for each category *)
  let flavor_score, flavor_reason =
    score_flavor (Answers.get_flavor responses) (Recipe.get_flavor recipe)
  in
  let time_score, time_reason =
    score_time_adv (Answers.get_time responses) (Recipe.cook_time recipe)
  in
  let occ_score, occ_reason =
    score_occ (Answers.get_occasion responses) (Recipe.get_occasions recipe)
  in
  (* Calculated weighted scores for flavor, time, and occasion *)
  let flavor_weighted = float_of_int weights.flavor_weight *. flavor_score in
  let time_weighted = float_of_int weights.cook_time_weight *. time_score in
  let occ_weighted = float_of_int weights.occasion_weight *. occ_score in
  let weighted_score =
    int_of_float
      ((flavor_weighted +. time_weighted +. occ_weighted)
      /. float_of_int
           (weights.flavor_weight + weights.cook_time_weight
          + weights.occasion_weight))
  in
  (* Create and return scored recipe *)
  {
    recipe;
    score = weighted_score;
    reason = flavor_reason ^ " | " ^ time_reason ^ " | " ^ occ_reason;
  }

(** [rank recipes responses] ranks the recipes in [recipes] based on how well
    they fit the user's preferences in [responses]. Requires that all inputted
    recipes do not violate the user's dietary restrictions. Returns the recipes
    ranked by their scores from highest to lowest. Sorting is stable - that is,
    if two recipes have the same score, they will be returned in the same order
    they were passed in as. *)
let rank weights responses recipes =
  let scored_recipes = List.map (score_and_explain weights responses) recipes in
  (* Sorts the list of scored recipes in decreasing order, starting with the
     recipe with the highest score. For example, if recipe 1 has a score of 5
     and recipe 2 has a score of 3, comparing the two yields a negative number,
     which means recipe 1 goes before recipe 2. Ties are currently broken
     arbitrarily *)
  List.stable_sort (fun rec1 rec2 -> rec2.score - rec1.score) scored_recipes

(** [get_recipe scored] returns the recipe in [scored] *)
let get_recipe scored = scored.recipe

(** [get_score scored_recipe] returns the score of the [scored_recipe] *)
let get_score scored = scored.score

(** [explain_score scored_recipe] returns the reason for the recipe's score *)
let explain_score scored = scored.reason

(** [init_weights flavor_weight time_weight occasion_weight] creates a new set
    of category weights to be used during scoring. Assumes that flavor_weight,
    time_weight, and occasion_weight are non-negative integers. *)
let init_weights flavor_weight time_weight occasion_weight =
  { flavor_weight; cook_time_weight = time_weight; occasion_weight }
