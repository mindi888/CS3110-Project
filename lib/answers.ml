(* ANSWER PAIRINGS *)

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

type answers = {
  flavor : Recipe.flavor option;
  allergens : Recipe.allergens list;
  restrict : Recipe.restrictions list;
  time : int;
  serving : int;
  occasion : Recipe.occasions list;
}

let check_positive name n =
  if n < 1 then invalid_arg (name ^ " must be positive")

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
