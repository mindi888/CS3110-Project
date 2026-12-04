(** Filters and scores lists of recipes based on user's criteria *)

(* TO-DO: MS3 - Implement post-ranking adjustments, vary weighting for more important attributes (ex: preferring faster prep time) *)
(* Questionable design choice (finalize for MS3): When user inputs additional preferences/restrictions after initial ranking, clients to scoring are responsible for calling the right methods to re-compute everything? *)

type scored_recipe
(** Type representation of a scored recipe, which contains a recipe, its score,
    and an explanation for its score. *)

type score_weights
(** Type representation of the user's chosen category weights, in which each
    scoring category is given an "importance" rating between 0-10, which acts as
    the category's weight in score calculation. For example, scoring a recipe
    with a weighting scheme where flavor_weight = 4, cook_time_weight = 10, and
    occasion_weight = 1 will produce the overall score (4 * flavor_score + 10 *
    cook_time_score + 1 * occasion_score)/(4 + 10 + 15), given the recipe's
    scores in each category. *)

val filter : Answers.answers -> Recipe.recipe list -> Recipe.recipe list
(** [filter responses recipes] removes all recipes in [recipes] that contain one
    or more of the allergens in the provided [responses] or fail to satisfy all of their restrictions. *)

val rank : score_weights -> Answers.answers -> Recipe.recipe list -> scored_recipe list
(** [rank responses recipes] ranks the recipes in [recipes] based on how well
    they fit the user's preferences in [responses]. Requires that all inputted
    recipes do not violate the user's dietary restrictions. Returns the recipes
    ranked by their scores from highest to lowest. *)

val get_recipe : scored_recipe -> Recipe.recipe
(** [get_recipe scored] returns the recipe in [scored] *)

val get_score : scored_recipe -> int
(** [get_score scored] returns the score of the [scored] *)

val explain_score : scored_recipe -> string
(** [explain_score scored] returns the reason for the recipe's score *)

val init_weights : int -> int -> int -> score_weights
(** [init_weights flavor_weight time_weight occasion_weight] creates a new set of category weights to be used during scoring. Assumes that flavor_weight, time_weight, and occasion_weight are non-negative integers. *)