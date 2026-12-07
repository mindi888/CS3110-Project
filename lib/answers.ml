(* ANSWER PAIRINGS

   Each list below pairs a label (answer choice) shown to the user with the
   value it stands for. The variants come from [Recipe] so every module uses the
   same set of answers. A label that maps to [None], [[]] or [max_int] means "no
   constraint". *)

let flavor_options =
  [
    ("Sweet", Some Recipe.Sweet);
    ("Savory", Some Recipe.Savory);
    ("No preference", None);
  ]

let occasion_options =
  [
    ("Dessert", [ Recipe.Dessert ]);
    ("Breakfast", [ Recipe.Breakfast ]);
    ("Lunch", [ Recipe.Lunch ]);
    ("Dinner", [ Recipe.Dinner ]);
    ("Snack", [ Recipe.Snack ]);
    ("Party", [ Recipe.Party ]);
    ("Side dish", [ Recipe.SideDish ]);
    ("Doesn't matter", []);
  ]

let allergens_options =
  [
    ("Gluten", [ Recipe.Gluten ]);
    ("Dairy", [ Recipe.Dairy ]);
    ("Red Meat", [ Recipe.Meat ]);
    ("Poultry", [ Recipe.Poultry ]);
    ("Eggs", [ Recipe.Eggs ]);
    ("Shellfish", [ Recipe.Shellfish ]);
    ("Fish", [ Recipe.Fish ]);
    ("Sesame", [ Recipe.Sesame ]);
    ("Nuts", [ Recipe.Nuts ]);
    ("Soy", [ Recipe.Soy ]);
    ("None of these", []);
  ]

let restrict_options =
  [
    ("Kosher", [ Recipe.Kosher ]);
    ("Vegan", [ Recipe.Vegan ]);
    ("Vegetarian", [ Recipe.Vegetarian ]);
    ("Halal", [ Recipe.Halal ]);
    ("None of these", []);
  ]

let time_options =
  [
    ("Under 30 minutes", 30);
    ("Under 1 hour", 60);
    ("Under 2 hours", 120);
    ("Doesn't matter", max_int);
  ]

let serving_options =
  List.map (fun n -> (string_of_int n, n)) [ 1; 2; 3; 4; 6; 8; 12 ]

(* Abstraction function: a record [{flavor; allergens; restrict; time; serving;
   occasion}] represents a user who prefers [flavor] ([None] means no
   preference), must avoid every allergen in [allergens], needs a recipe meeting
   every restriction in [restrict], has at most [time] minutes to cook, wants
   [serving] servings, and is cooking for any of the occasions in [occasion]
   ([[]] means any occasion).

   Representation invariant: [time] and [serving] must be greater than 1. *)
type answers = {
  flavor : Recipe.flavor option;
  allergens : Recipe.allergens list;
  restrict : Recipe.restrictions list;
  time : int;
  serving : int;
  occasion : Recipe.occasions list;
}

(* [check_positive name n] returns unit if [n >= 1]. Raises: [Invalid_argument]
   with the message "[name] must be positive" if [n < 1]. *)
let check_positive name n =
  if n < 1 then invalid_arg (name ^ " must be positive")

(* [make ~flavor ~allergens ~restrict ~time ~serving ~occasion] is the answers
   with those fields. Raises: [Invalid_argument] if [time] or [serving] is less
   than 1, which keeps the representation invariant. *)
let make ~flavor ~allergens ~restrict ~time ~serving ~occasion =
  check_positive "Time" time;
  check_positive "Serving" serving;
  { flavor; allergens; restrict; time; serving; occasion }

let get_flavor a = a.flavor
let get_allergens a = a.allergens
let get_restrict a = a.restrict
let get_time a = a.time
let get_serving a = a.serving
let get_occasion a = a.occasion
