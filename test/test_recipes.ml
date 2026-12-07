open OUnit2
open Recipebook

let recipes = Recipe.load_all "../data"

let rec checkIng num lst =
  match (num, lst) with
  | [], [] -> true
  | len :: rest, (_, l) :: r -> len = List.length l && checkIng rest r
  | _ -> false

let testMatcha =
  [
    ( "Test if matcha cookie recipes were properly parsed" >:: fun _ ->
      let matcha =
        List.find (fun r -> Recipe.get_name r = "Matcha Cookies") recipes
      in
      assert_equal Recipe.Sweet (Recipe.get_flavor matcha);
      assert_equal [ Recipe.Gluten; Dairy; Eggs ] (Recipe.get_allergens matcha);
      assert_equal [ Recipe.Vegetarian; Kosher ] (Recipe.get_restrict matcha);
      assert_equal [ Recipe.Dessert; Party ] (Recipe.get_occasions matcha);
      assert_equal 35 (Recipe.cook_time matcha);
      assert_equal 24 (Recipe.servings matcha);
      let directions = Recipe.get_directions matcha in
      assert_equal "Preheat oven to 350° F" (List.hd directions);
      assert_equal
        "Optional: for frog faces, melt dark chocolate and use piping bag to \
         decorate"
        (List.hd (List.rev directions));
      let ing_lst = Recipe.get_ing matcha in
      let headers = List.map fst ing_lst in
      assert_equal [ "Dry"; "Wet"; "Optional Topping" ] headers;
      assert_bool "check if group sizes wrong" (checkIng [ 4; 5; 2 ] ing_lst);
      let ing = List.assoc "Optional Topping" ing_lst in
      assert_equal
        [
          { Recipe.item = "White Chocolate Chips"; amount = 0.5; unit = "Cup" };
          { Recipe.item = "Dark Chocolate Chips"; amount = 0.5; unit = "Cup" };
        ]
        ing );
  ]

let testMac =
  [
    ( "Test if the vegan mac and cheese were properly parsed" >:: fun _ ->
      let mac =
        List.find (fun r -> Recipe.get_name r = "Vegan Mac and Cheese") recipes
      in
      assert_equal Recipe.Savory (Recipe.get_flavor mac);
      assert_equal [ Recipe.Gluten; Nuts; Soy ] (Recipe.get_allergens mac);
      assert_equal
        [ Recipe.Kosher; Vegan; Vegetarian; Halal ]
        (Recipe.get_restrict mac);
      assert_equal [ Recipe.Dinner; Party ] (Recipe.get_occasions mac);
      assert_equal 45 (Recipe.cook_time mac);
      assert_equal 8 (Recipe.servings mac);
      let directions = Recipe.get_directions mac in
      assert_equal
        "Bring a large pot of water to a boil for the macaroni. Add generous \
         amount of salt and cook 1 minute less than time indicated on box"
        (List.hd directions);
      assert_equal
        "Bake for 20 minutes or until topping is golden brown. Once done, take \
         out of the oven and cool for 10 to 20 minutes"
        (List.hd (List.rev directions));
      let ing_lst = Recipe.get_ing mac in
      let headers = List.map fst ing_lst in
      assert_equal [ "Cheese Sauce"; "Crispy Topping"; "Macaroni" ] headers;
      assert_bool "check if group sizes wrong" (checkIng [ 15; 4; 2 ] ing_lst);
      let ing = List.assoc "Cheese Sauce" ing_lst in
      let paprika = List.find (fun s -> s.Recipe.item = "smoked paprika") ing in
      assert_equal
        { Recipe.item = "smoked paprika"; amount = 0.5; unit = "TSP" }
        paprika;
      let carrot = List.find (fun s -> s.Recipe.item = "carrot") ing in
      assert_equal { Recipe.item = "carrot"; amount = 1.0; unit = "" } carrot );
  ]

let ing item amount unit = { Recipe.item; amount; unit }

(**[ing_eq a b] checks that the ingredient object is equal. Amount error is less
   than < 1e-6*)
let ing_eq (a : Recipe.ingredient) (b : Recipe.ingredient) =
  a.item = b.item && a.unit = b.unit && Float.abs (a.amount -. b.amount) < 1e-6

let testConversion =
  [
    ( "doubling by a whole factor" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "flour" 2. "Cup")
        (Recipe.scale (ing "flour" 1. "Cup") 2.) );
    ( "smaller by a 1/4" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "flour" 0.25 "Cup")
        (Recipe.scale (ing "flour" 1. "Cup") 0.25) );
    ( "Increase by 1.5 but with object with only whole values" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "egg" 2. "")
        (Recipe.scale (ing "egg" 1. "") 1.5) );
    ( "decrease by a repeating fraction" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "salt" 0.25 "Cup")
        (Recipe.scale (ing "salt" 2. "Cup") (1. /. 7.)) );
    ( "smallest value is not 0 for eggs" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "egg" 1. "")
        (Recipe.scale (ing "egg" 1. "") 0.5) );
    ( "scaled amount is not 0" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "salt" 0.0625 "Cup")
        (Recipe.scale (ing "salt" 1. "Cup") (1. /. 24.)) );
    ( "increase with a repeating fraction" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "salt" 1.5 "Cup")
        (Recipe.scale (ing "salt" 1. "Cup") (35. /. 24.)) );
    ( "Oz is rounded to 2 decimal places" >:: fun _ ->
      assert_equal ~cmp:ing_eq
        (ing "chocolate" 0.38 "Oz")
        (Recipe.scale (ing "chocolate" 3. "Oz") (1. /. 8.)) );
    ( "lbs scaled by 1/24, should have smallest value 0.125" >:: fun _ ->
      assert_equal ~cmp:ing_eq
        (ing "chocolate" 0.125 "lbs")
        (Recipe.scale (ing "chocolate" 1. "lbs") (1. /. 24.)) );
    ( "Cloves round to a whole number" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "garlic" 2. "Cloves")
        (Recipe.scale (ing "garlic" 3. "Cloves") 0.5) );
    ( "Box never go below 1" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "pasta" 1. "Box")
        (Recipe.scale (ing "pasta" 1. "Box") 0.5) );
    ( "Change in 1/3 gives decimal 0.33" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "sugar" 0.33 "Cup")
        (Recipe.scale (ing "sugar" 1. "Cup") (1. /. 3.)) );
    ( "Change in 2/3 gives decimal 0.66" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "sugar" 0.66 "Cup")
        (Recipe.scale (ing "sugar" 2. "Cup") (1. /. 3.)) );
    ( "whole part stays the same but fraction is correctly rounded" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "flour" 1.66 "Cup")
        (Recipe.scale (ing "flour" 1. "Cup") (5. /. 3.)) );
    ( "fraction close to 1 rounds up to next whole" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "flour" 2. "Cup")
        (Recipe.scale (ing "flour" 1. "Cup") 1.9) );
    ( "scaling by 1 changes nothing" >:: fun _ ->
      assert_equal ~cmp:ing_eq (ing "vanilla" 1.5 "TSP")
        (Recipe.scale (ing "vanilla" 1.5 "TSP") 1.) );
  ]

let tests = "test suite" >::: testMatcha @ testMac @ testConversion
let _ = run_test_tt_main tests
