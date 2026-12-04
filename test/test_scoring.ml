open OUnit2
open Recipebook

(* --------------- LOAD ALL RECIPES FOR LATER USE ------------------------ *)
let recipes = Recipe.load_all "../data"

(* --------------- HELPER METHODS FOR RECIPE INDEXING & SCORING ---------- *)
let get_recipe name = List.find (fun r -> Recipe.get_name r = name) recipes

let check_scores (recipe, score, explanation) scored =
  assert_equal recipe (Scoring.get_recipe scored);
  assert_equal score (Scoring.get_score scored);
  assert_equal explanation (Scoring.explain_score scored)

let ms2_weights = Scoring.init_weights 1 1 0

(* --------------- BEGINNING OF FILTERING TESTS ---------------------------- *)

let all_empty _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:30
      ~serving:2 ~occasion:[]
  in
  let filtered = Scoring.filter answers [] in
  assert_equal filtered []

let no_recipes _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[ Recipe.Gluten ]
      ~restrict:[ Recipe.Vegan ] ~time:30 ~serving:2 ~occasion:[]
  in
  let filtered = Scoring.filter answers [] in
  assert_equal filtered []

let no_allergens_or_restrict _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:30
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let filtered = Scoring.filter answers [ matcha ] in
  assert_equal [ matcha ] filtered

let free_of_allergens _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet)
      ~allergens:[ Recipe.Gluten; Recipe.Fish ]
      ~restrict:[] ~time:30 ~serving:2 ~occasion:[]
  in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ cheesecake ] in
  assert_equal [ cheesecake ] filtered

let allergen_found_only _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet)
      ~allergens:[ Recipe.Gluten; Recipe.Fish ]
      ~restrict:[] ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ matcha; cheesecake ] in
  assert_equal [ cheesecake ] filtered

let meets_all_restrictions _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[]
      ~restrict:[ Recipe.Halal; Recipe.Kosher; Recipe.Vegan; Recipe.Vegetarian ]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let kale = get_recipe "Kale Side Dish" in
  let rice = get_recipe "Fried Rice" in
  let filtered = Scoring.filter answers [ kale; rice ] in
  assert_equal [ kale; rice ] filtered

let restriction_violated _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[]
      ~restrict:[ Recipe.Halal; Recipe.Kosher; Recipe.Vegan; Recipe.Vegetarian ]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let kale = get_recipe "Kale Side Dish" in
  let rice = get_recipe "Fried Rice" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ kale; cheesecake; rice ] in
  assert_equal [ kale; rice ] filtered

let recipe_list_okay _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet)
      ~allergens:[ Recipe.Fish; Recipe.Shellfish ]
      ~restrict:[ Recipe.Halal; Recipe.Vegetarian ]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let kale = get_recipe "Kale Side Dish" in
  let rice = get_recipe "Fried Rice" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ kale; cheesecake; rice ] in
  assert_equal [ kale; cheesecake; rice ] filtered

let one_allergen_one_restrict _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[ Recipe.Soy ]
      ~restrict:[ Recipe.Vegan ] ~time:30 ~serving:2 ~occasion:[]
  in
  let kale = get_recipe "Kale Side Dish" in
  let rice = get_recipe "Fried Rice" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ kale; cheesecake; rice ] in
  assert_equal [ rice ] filtered

let allergen_and_restrict_violated _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[ Recipe.Dairy ]
      ~restrict:[ Recipe.Vegan ] ~time:30 ~serving:2 ~occasion:[]
  in
  let kale = get_recipe "Kale Side Dish" in
  let rice = get_recipe "Fried Rice" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ kale; cheesecake; rice ] in
  assert_equal [ kale; rice ] filtered

let ignore_preferences _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[ Recipe.Dairy ]
      ~restrict:[ Recipe.Vegan ] ~time:60 ~serving:8
      ~occasion:[ Recipe.Breakfast ]
  in
  let kale = get_recipe "Kale Side Dish" in
  let rice = get_recipe "Fried Rice" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ kale; cheesecake; rice ] in
  assert_equal [ kale; rice ] filtered

let single_allergen_drop _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[ Recipe.Dairy ]
      ~restrict:[] ~time:60 ~serving:8 ~occasion:[]
  in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let filtered = Scoring.filter answers [ cheesecake ] in
  assert_equal [] filtered

(* --------------------- BEGINNING OF RANKING TESTS ------------------------ *)

(* MS2 TESTS - NOT INCLUDING MS3 ADDITIONS: Scoring is entirely based on flavor 
  and cook time - all occasion information is omitted (weight = 0) 
  NOTE: Tests and expected outputs were altered during MS3 work period to 
  account for new variants, an updated scoring system with equal weights in the 
  flavor and scoring categories, advanced time scoring, and a new message 
  format. *)

(* ----------------- SCORING TESTS: FLAVOR AND TIME ONLY ------------------- *)

let empty_list _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:30
      ~serving:2 ~occasion:[]
  in
  let ranked = Scoring.rank ms2_weights answers [] in
  assert_equal [] ranked

let recipe_zero_score _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  match ranked with
  | [] ->
      assert_failure "The ranking of a single-recipe list should have length 1"
  | [ scored ] ->
      check_scores
        ( matcha,
          0,
          "Does not match flavor preference | Cook time over 30 minutes | No \
           occasions specified" )
        scored
  | _ ->
      assert_failure "The ranking of a single-recipe list should have length 1"

let yes_flavor_no_time _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:30
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  match ranked with
  | [] ->
      assert_failure "The ranking of a single-recipe list should have length 1"
  | [ scored ] ->
      check_scores
        ( matcha,
          50,
          "Sweet | Cook time over 30 minutes | No occasions specified" )
        scored
  | _ ->
      assert_failure "The ranking of a single-recipe list should have length 1"

let no_flavor_yes_time _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:60 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  match ranked with
  | [] ->
      assert_failure "The ranking of a single-recipe list should have length 1"
  | [ scored ] ->
      check_scores
        ( matcha,
          60,
          "Does not match flavor preference | Finishes cooking in 35 minutes | \
           No occasions specified" )
        scored
  | _ ->
      assert_failure "The ranking of a single-recipe list should have length 1"

let no_flavor_exact_time _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:35 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  match ranked with
  | [] ->
      assert_failure "The ranking of a single-recipe list should have length 1"
  | [ scored ] ->
      check_scores
        ( matcha,
          50,
          "Does not match flavor preference | Finishes cooking in 35 minutes | \
           No occasions specified" )
        scored
  | _ ->
      assert_failure "The ranking of a single-recipe list should have length 1"

let flavor_and_time_match _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:60
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  match ranked with
  | [] ->
      assert_failure "The ranking of a single-recipe list should have length 1"
  | [ scored ] ->
      check_scores
        ( matcha,
          110,
          "Sweet | Finishes cooking in 35 minutes | No occasions specified" )
        scored
  | _ ->
      assert_failure "The ranking of a single-recipe list should have length 1"

let no_flavor_preference _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:60 ~serving:2
      ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let ranked_matcha = Scoring.rank ms2_weights answers [ matcha ] in
  let ranked_rice = Scoring.rank ms2_weights answers [ rice ] in
  let _ =
    match ranked_matcha with
    | [] ->
        assert_failure
          "The ranking of a single-recipe list should have length 1"
    | [ scored ] ->
        check_scores
          ( matcha,
            60,
            "No flavor preference specified | Finishes cooking in 35 minutes | \
             No occasions specified" )
          scored
    | _ ->
        assert_failure
          "The ranking of a single-recipe list should have length 1"
  in
  match ranked_rice with
  | [] ->
      assert_failure "The ranking of a single-recipe list should have length 1"
  | [ scored ] ->
      check_scores
        ( rice,
          68,
          "No flavor preference specified | Finishes cooking in 15 minutes | \
           No occasions specified" )
        scored
  | _ ->
      assert_failure "The ranking of a single-recipe list should have length 1"

(* -------------- RANKING TESTS: FLAVOR AND TIME SCORING ONLY -------------- *)

let independent_scores _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:35 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let ranked = Scoring.rank ms2_weights answers [ rice; matcha; cheesecake ] in
  match ranked with
  | [] ->
      assert_failure "The ranking of a three-recipe list should have length 3"
  | [ scored_rice; scored_matcha; scored_cheesecake ] ->
      check_scores
        ( rice,
          114,
          "Savory | Finishes cooking in 15 minutes | No occasions specified" )
        scored_rice;
      check_scores
        ( matcha,
          50,
          "Does not match flavor preference | Finishes cooking in 35 minutes | \
           No occasions specified" )
        scored_matcha;
      check_scores
        ( cheesecake,
          0,
          "Does not match flavor preference | Cook time over 35 minutes | No \
           occasions specified" )
        scored_cheesecake
  | _ ->
      assert_failure "The ranking of a three-recipe list should have length 3"

let both_zero _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let ranked = Scoring.rank ms2_weights answers [ matcha; cheesecake ] in
  match ranked with
  | [] -> assert_failure "The ranking of a two-recipe list should have length 2"
  | [ scored_matcha; scored_cheesecake ] ->
      check_scores
        ( matcha,
          0,
          "Does not match flavor preference | Cook time over 30 minutes | No \
           occasions specified" )
        scored_matcha;
      check_scores
        ( cheesecake,
          0,
          "Does not match flavor preference | Cook time over 30 minutes | No \
           occasions specified" )
        scored_cheesecake
  | _ -> assert_failure "The ranking of a two-recipe list should have length 2"

let both_one _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:30
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let pad_thai = get_recipe "Chicken Pad Thai" in
  let ranked = Scoring.rank ms2_weights answers [ matcha; pad_thai ] in
  match ranked with
  | [] -> assert_failure "The ranking of a two-recipe list should have length 2"
  | [ scored_matcha; scored_pad ] ->
      check_scores
        ( matcha,
          50,
          "Sweet | Cook time over 30 minutes | No occasions specified" )
        scored_matcha;
      check_scores
        ( pad_thai,
          50,
          "Does not match flavor preference | Finishes cooking in 30 minutes | \
           No occasions specified" )
        scored_pad
  | _ -> assert_failure "The ranking of a two-recipe list should have length 2"

let first_score_better _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let ranked = Scoring.rank ms2_weights answers [ rice; matcha ] in
  match ranked with
  | [] -> assert_failure "The ranking of a two-recipe list should have length 2"
  | [ scored_rice; scored_matcha ] ->
      check_scores
        ( rice,
          112,
          "Savory | Finishes cooking in 15 minutes | No occasions specified" )
        scored_rice;
      check_scores
        ( matcha,
          0,
          "Does not match flavor preference | Cook time over 30 minutes | No \
           occasions specified" )
        scored_matcha
  | _ -> assert_failure "The ranking of a two-recipe list should have length 2"

let second_score_better _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let ranked = Scoring.rank ms2_weights answers [ matcha; rice ] in
  match ranked with
  | [] -> assert_failure "The ranking of a two-recipe list should have length 2"
  | [ scored_rice; scored_matcha ] ->
      check_scores
        ( rice,
          112,
          "Savory | Finishes cooking in 15 minutes | No occasions specified" )
        scored_rice;
      check_scores
        ( matcha,
          0,
          "Does not match flavor preference | Cook time over 30 minutes | No \
           occasions specified" )
        scored_matcha
  | _ -> assert_failure "The ranking of a two-recipe list should have length 2"

let some_same_scores _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let tomato = get_recipe "Tomato and Egg Stir Fry" in
  let ranked = Scoring.rank ms2_weights answers [ rice; matcha; tomato ] in
  match ranked with
  | [] -> assert_failure "The ranking of a two-recipe list should have length 3"
  | [ scored_rice; scored_tomato; scored_matcha ] ->
      check_scores
        ( rice,
          112,
          "Savory | Finishes cooking in 15 minutes | No occasions specified" )
        scored_rice;
      check_scores
        ( tomato,
          112,
          "Savory | Finishes cooking in 15 minutes | No occasions specified" )
        scored_tomato;
      check_scores
        ( matcha,
          0,
          "Does not match flavor preference | Cook time over 30 minutes | No \
           occasions specified" )
        scored_matcha
  | _ -> assert_failure "The ranking of a two-recipe list should have length 3"

let same_category_weights _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:35
      ~serving:2 ~occasion:[]
  in
  let chicken = get_recipe "Scallion Chicken" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let ranked = Scoring.rank ms2_weights answers [ chicken; cheesecake ] in
  match ranked with
  | [] -> assert_failure "The ranking of a two-recipe list should have length 2"
  | [ scored_chicken; scored_cheesecake ] ->
      check_scores
        ( chicken,
          50,
          "Does not match flavor preference | Finishes cooking in 35 minutes | \
           No occasions specified" )
        scored_chicken;
      check_scores
        ( cheesecake,
          50,
          "Sweet | Cook time over 35 minutes | No occasions specified" )
        scored_cheesecake
  | _ -> assert_failure "The ranking of a two-recipe list should have length 2"

(* -------------------------- ALL TEST SUITES ------------------------------ *)

let filter_tests_suite =
  "Filtering test suite"
  >::: [
         "Filtering an empty recipe list with no allergens or restrictions in \
          answers should return the empty list" >:: all_empty;
         "Filtering an empty recipe list with allergens and restrictions in \
          answers should return the empty list" >:: no_recipes;
         "Filtering a non-empty recipe list with no allergens or restrictions \
          in answers should return the entire list unchanged"
         >:: no_allergens_or_restrict;
         "Filtering with allergens, no restrictions, and a non-empty recipe \
          list that does not contain the allergens returns the entire list"
         >:: free_of_allergens;
         "Filtering with allergens, no restrictions, and a non-empty recipe \
          list with one recipe with a single allergen drops the recipe"
         >:: allergen_found_only;
         "Filtering with no allergens, multiple restrictions, and a non-empty \
          recipe list that meets the restrictions returns the list unchanged"
         >:: meets_all_restrictions;
         "Filtering with no allergens, multiple restrictions, and a recipe \
          list with one recipe that satisfies but not all restrictions drops \
          the recipe" >:: restriction_violated;

         "Filtering with both allergens, restrictions, and a recipe list that \
          meets all criteria returns the entire list" >:: recipe_list_okay;
         "Filtering with allergens, restrictions, and a recipe list where one \
          recipe contains an allergen and the other violates a restriction"
         >:: one_allergen_one_restrict;
         "A recipe that contains both an allergen and does not meet a \
          restriction is removed from the list"
         >:: allergen_and_restrict_violated;
         "Varying soft preferences like flavor and cook time should not change \
          filtering results" >:: ignore_preferences;
         "A recipe with several allergens should be dropped if at least one is \
          met by the user" >:: single_allergen_drop;
       ]

let rank_tests_ms2_suite =
  "Ranking test suite for MS2. Includes basic scoring tests and validates the \
   order of recipes after ranking is performed. All tests in this suite are \
   designed to only use flavor and cook time in scoring, with the weight of \
   the occasion category set to 0."
  >::: [
         "Ranking an empty recipe list should return the empty list"
         >:: empty_list;
         "Ranking a recipe list with a single recipe that does not meet any \
          preferences should return a single-element list with a score of 0 \
          and the proper explanation" >:: recipe_zero_score;
         "Ranking a single recipe with a flavor match but no time match should \
          return a single-element list with a score of 50 and the proper \
          explanation" >:: yes_flavor_no_time;
         "Ranking a single recipe with no flavor match but with a time match \
          should return a single-element list with the appropriate score and \
          the proper explanation" >:: no_flavor_yes_time;
         "A single recipe with no flavor match and an exact time match should \
          have a score of 50 and the proper explanation"
         >:: no_flavor_exact_time;
         "A single recipe with both a flavor match and a time match should \
          have a score of at least 100 with the proper explanation"
         >:: flavor_and_time_match;
         "A flavor preference of 'Either' gives both savory and sweet recipes \
          a flavor score of 0 with the proper explanation"
         >:: no_flavor_preference;
         
         "Ranking a list of three recipes that satisfy none, one, or both of \
          the user's preferences should produce the correct score and \
          explanation for each recipe" >:: independent_scores;
         "Ranking two recipes that both get a score of 0 should return the \
          scored recipes in the same order they were passed in, with the \
          correct explanations" >:: both_zero;
         "Ranking two recipes that both get the same score should return the \
          scored recipes in the same order they were passed in, with the \
          correct explanations" >:: both_one;
         "If the first recipe has a higher score than the second, the scored \
          recipes are ordered the same way they were passed in, with the \
          correct scores and explanations" >:: first_score_better;
         "If the second recipe has a higher score than the first, their order \
          is swapped in the returned list, and both have the correct \
          score/explanations" >:: second_score_better;
         "If two recipes have the same score, they are listed consecutively in \
          the returned list, ordered correctly relative to the other recipes, \
          and have the correct scores/explanations" >:: some_same_scores;
         "Ranking two recipes that both get a score of 50 but for different \
          reasons should return the recipes in the same order they were passed \
          in, with the correct explanations" >:: same_category_weights;
       ]

let _ =
  run_test_tt_main ("Tests" >::: [ filter_tests_suite; rank_tests_ms2_suite ])
