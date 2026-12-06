open Yojson.Basic.Util

let () = Random.self_init ()

type flavor =
  | Sweet
  | Savory

type restrictions =
  | Vegan
  | Vegetarian
  | Halal
  | Kosher

type allergens =
  | Gluten
  | Dairy
  | Meat
  | Poultry
  | Fish
  | Shellfish
  | Nuts
  | Sesame
  | Eggs
  | Soy

type occasions =
  | Dessert
  | Breakfast
  | Dinner
  | Lunch
  | Snack
  | Party
  | SideDish

type ingredient = {
  item : string;
  amount : float;
  unit : string;
}

type recipe = {
  name : string;
  flavor : flavor;
  allergens : allergens list;
  restricts : restrictions list;
  occasion : occasions list;
  cook_time : int;
  servings : int;
  ingredients : (string * ingredient list) list;
  directions : string list;
}

let flavor_to_str = function
  | "sweet" -> Sweet
  | "savory" -> Savory
  | _ -> failwith "not a valid type restrictions"

let restrict = function
  | "vegan" -> Vegan
  | "vegetarian" -> Vegetarian
  | "halal" -> Halal
  | "kosher" -> Kosher
  | _ -> failwith "not a valid type restrictions"

(**[allergy a] matches the allergy (string) to a allergy variant type*)
let allergy = function
  | "gluten" -> Gluten
  | "dairy" -> Dairy
  | "meat" -> Meat
  | "poultry" -> Poultry
  | "fish" -> Fish
  | "shellfish" -> Shellfish
  | "nuts" -> Nuts
  | "sesame" -> Sesame
  | "eggs" -> Eggs
  | "soy" -> Soy
  | _ -> failwith "not a valid type allergy"

(**[occasion o] matches the occasion (string) to a occasion variant type*)
let occasion = function
  | "snack" -> Snack
  | "side dish" -> SideDish
  | "lunch" -> Lunch
  | "dinner" -> Dinner
  | "dessert" -> Dessert
  | "party" -> Party
  | "breakfast" -> Breakfast
  | _ -> failwith "not a valid occasion"

let parse_ingredients ing =
  ing
  |> List.map (fun (g, i) -> (g, i |> to_list))
  |> List.map (fun (g, i) ->
      ( g,
        List.map
          (fun x ->
            {
              item = x |> member "item" |> to_string;
              amount = x |> member "amount" |> to_number;
              unit = x |> member "unit" |> to_string;
            })
          i ))

let create json =
  {
    name = json |> member "name" |> to_string;
    flavor = json |> member "flavor" |> to_string |> flavor_to_str;
    allergens =
      json |> member "allergens" |> to_list |> List.map to_string
      |> List.map allergy;
    restricts =
      json |> member "restrictions" |> to_list |> List.map to_string
      |> List.map restrict;
    occasion =
      json |> member "occasions" |> to_list |> List.map to_string
      |> List.map occasion;
    cook_time = json |> member "cooking_time_min" |> to_int;
    servings = json |> member "servings" |> to_int;
    ingredients = json |> member "ingredients" |> to_assoc |> parse_ingredients;
    directions = json |> member "directions" |> to_list |> List.map to_string;
  }

let load_all dir =
  Sys.readdir dir |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".json")
  |> List.map (fun f -> Filename.concat dir f)
  |> List.map Yojson.Basic.from_file
  |> List.map create

let shuffle (l: recipe list) = BatList.shuffle l

let get_name r = r.name
let get_flavor r = r.flavor
let get_restrict r = r.restricts
let get_allergens r = r.allergens
let get_occasions r = r.occasion
let cook_time r = r.cook_time
let servings r = r.servings
let get_ing r = r.ingredients
let get_directions r = r.directions

let frac x =
  let fractions = [ 0.; 0.0625; 0.125; 0.25; 0.33; 0.5; 0.66; 0.75; 1. ] in
  let whole = Float.trunc x in
  let deci = x -. whole in
  let closest =
    List.fold_left
      (fun best n ->
        let diff = Float.abs (deci -. n) in
        if diff < Float.abs (deci -. best) then n else best)
      0.0 fractions
  in
  whole +. closest

let scale i s =
  if i.unit = "Oz" || i.unit = "lbs" then
    {
      i with
      amount = Float.max 0.125 (Float.round (i.amount *. s *. 100.) /. 100.);
    }
  else
    let x = i.amount *. s in
    match i.unit with
    | "" | "Fillets" | "Cloves"| "Pieces"| "box" | "Cubes" ->
        { i with amount = Float.max 1. (Float.round x) }
    | _ -> { i with amount = Float.max 0.0625 (frac x) }
