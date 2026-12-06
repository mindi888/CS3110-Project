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

let rec check_ranking expected_rank actual_rank =
  match (expected_rank, actual_rank) with
  | [], [] -> assert_bool "This should be true" true
  | [], _ | _, [] ->
      assert_failure
        (Printf.sprintf
           "Actual ranking should have the same length as expected ranking, \
            but expected ranking length differs from actual ranking length by \
            %d"
           (List.length expected_rank - List.length actual_rank))
  | exp_scored :: exp_rest, actual_scored :: actual_rest ->
      check_scores exp_scored actual_scored;
      check_ranking exp_rest actual_rest

let ms2_weights = Scoring.init_weights 1 1 0
let occ_only_weights = Scoring.init_weights 0 0 1
let adv_time_weights = Scoring.init_weights 0 1 0
let include_all_weights = Scoring.init_weights 1 1 1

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
   and cook time - all occasion information is omitted (weight = 0) NOTE: Tests
   and expected outputs were altered during MS3 work period to account for new
   variants, an updated scoring system with equal weights in the flavor and
   scoring categories, advanced time scoring, and a new message format. *)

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
  let expected =
    [
      ( matcha,
        0,
        "Does not match flavor preference | Cook time over 30 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  check_ranking expected ranked

let yes_flavor_no_time _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:30
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      (matcha, 50, "Sweet | Cook time over 30 minutes | No occasions specified");
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  check_ranking expected ranked

let no_flavor_yes_time _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:60 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        60,
        "Does not match flavor preference | Finishes cooking in 35 minutes | \
         No occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  check_ranking expected ranked

let no_flavor_exact_time _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:35 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        50,
        "Does not match flavor preference | Finishes cooking in 35 minutes | \
         No occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  check_ranking expected ranked

let flavor_and_time_match _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:60
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        110,
        "Sweet | Finishes cooking in 35 minutes | No occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha ] in
  check_ranking expected ranked

let no_flavor_preference _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:60 ~serving:2
      ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let expected_matcha =
    [
      ( matcha,
        60,
        "No flavor preference specified | Finishes cooking in 35 minutes | No \
         occasions specified" );
    ]
  in
  let expected_rice =
    [
      ( rice,
        68,
        "No flavor preference specified | Finishes cooking in 15 minutes | No \
         occasions specified" );
    ]
  in
  let ranked_matcha = Scoring.rank ms2_weights answers [ matcha ] in
  let ranked_rice = Scoring.rank ms2_weights answers [ rice ] in
  check_ranking expected_matcha ranked_matcha;
  check_ranking expected_rice ranked_rice

(* --------- RANKING TESTS (PART 1): FLAVOR AND TIME SCORING ONLY ---------- *)

let independent_scores _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:35 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let expected =
    [
      ( rice,
        114,
        "Savory | Finishes cooking in 15 minutes | No occasions specified" );
      ( matcha,
        50,
        "Does not match flavor preference | Finishes cooking in 35 minutes | \
         No occasions specified" );
      ( cheesecake,
        0,
        "Does not match flavor preference | Cook time over 35 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ rice; matcha; cheesecake ] in
  check_ranking expected ranked

let both_zero _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let expected =
    [
      ( matcha,
        0,
        "Does not match flavor preference | Cook time over 30 minutes | No \
         occasions specified" );
      ( cheesecake,
        0,
        "Does not match flavor preference | Cook time over 30 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha; cheesecake ] in
  check_ranking expected ranked

let both_one _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:30
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let pad_thai = get_recipe "Chicken Pad Thai" in
  let expected =
    [
      (matcha, 50, "Sweet | Cook time over 30 minutes | No occasions specified");
      ( pad_thai,
        50,
        "Does not match flavor preference | Finishes cooking in 30 minutes | \
         No occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha; pad_thai ] in
  check_ranking expected ranked

let first_score_better _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let expected =
    [
      ( rice,
        112,
        "Savory | Finishes cooking in 15 minutes | No occasions specified" );
      ( matcha,
        0,
        "Does not match flavor preference | Cook time over 30 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ rice; matcha ] in
  check_ranking expected ranked

let second_score_better _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let expected =
    [
      ( rice,
        112,
        "Savory | Finishes cooking in 15 minutes | No occasions specified" );
      ( matcha,
        0,
        "Does not match flavor preference | Cook time over 30 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ matcha; rice ] in
  check_ranking expected ranked

let some_same_scores _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:30 ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let rice = get_recipe "Fried Rice" in
  let tomato = get_recipe "Tomato and Egg Stir Fry" in
  let expected =
    [
      ( rice,
        112,
        "Savory | Finishes cooking in 15 minutes | No occasions specified" );
      ( tomato,
        112,
        "Savory | Finishes cooking in 15 minutes | No occasions specified" );
      ( matcha,
        0,
        "Does not match flavor preference | Cook time over 30 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ rice; matcha; tomato ] in
  check_ranking expected ranked

let same_category_weights _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Sweet) ~allergens:[] ~restrict:[] ~time:35
      ~serving:2 ~occasion:[]
  in
  let chicken = get_recipe "Scallion Chicken" in
  let cheesecake = get_recipe "Blender Cheesecake" in
  let expected =
    [
      ( chicken,
        50,
        "Does not match flavor preference | Finishes cooking in 35 minutes | \
         No occasions specified" );
      ( cheesecake,
        50,
        "Sweet | Cook time over 35 minutes | No occasions specified" );
    ]
  in
  let ranked = Scoring.rank ms2_weights answers [ chicken; cheesecake ] in
  check_ranking expected ranked

(* MS3 TESTS: Scoring is based on flavor, time, AND occasion subscores, with
   each category having equal weight. The first set of tests validate occasion
   scoring in isolation by setting the category weights for time and flavor to
   0. The second set of tests validate advanced time scoring in isolation by
   setting the category weights for flavor and occasion to 0. The third set of
   tests examine how the rank function performs when all three sub-categories
   are taken into account with equal weights.

   NOTE: While adjustable category weighting was added to the Scoring module in
   MS3, we decided to omit that feature from the final product due to the
   fast-approaching MS3 deadline. As of now, category weighting is mostly being
   used for testing purposes (ex: to set a category's weight to 0). Hence, there
   are no formal tests for category weighting, but our calculations and other
   tests indicate that ranking behaves as expected in the case where each
   category has weights of either 0 or 1. *)

(* ------------------- OCCASION SCORING: ISOLATED TESTS -------------------- *)
let no_occasion_preference _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2 ~occasion:[]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        0,
        "No flavor preference specified | No time preference specified | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ matcha ] in
  check_ranking expected ranked

let single_occ_no_match _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2 ~occasion:[ Recipe.Breakfast ]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        0,
        "No flavor preference specified | No time preference specified | Does \
         not meet specified occasions" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ matcha ] in
  check_ranking expected ranked

let single_occ_match_exact _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2 ~occasion:[ Recipe.SideDish ]
  in
  let kale = get_recipe "Kale Side Dish" in
  let expected =
    [
      ( kale,
        100,
        "No flavor preference specified | No time preference specified | Works \
         for side dish" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ kale ] in
  check_ranking expected ranked

let single_occ_match_extra _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2 ~occasion:[ Recipe.Dessert ]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        100,
        "No flavor preference specified | No time preference specified | Works \
         for dessert" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ matcha ] in
  check_ranking expected ranked

let two_occs_no_match _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2
      ~occasion:[ Recipe.Dinner; Recipe.Lunch ]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        0,
        "No flavor preference specified | No time preference specified | Does \
         not meet specified occasions" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ matcha ] in
  check_ranking expected ranked

let two_occs_match_first _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2
      ~occasion:[ Recipe.Dessert; Recipe.Snack ]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        100,
        "No flavor preference specified | No time preference specified | Works \
         for dessert" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ matcha ] in
  check_ranking expected ranked

let two_occs_match_snd _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2
      ~occasion:[ Recipe.Party; Recipe.Snack ]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        100,
        "No flavor preference specified | No time preference specified | Works \
         for party" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ matcha ] in
  check_ranking expected ranked

let two_occs_match_both_exact _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2
      ~occasion:[ Recipe.Dessert; Recipe.Party ]
  in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( matcha,
        100,
        "No flavor preference specified | No time preference specified | Works \
         for dessert, party" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ matcha ] in
  check_ranking expected ranked

let two_occs_match_both_extra _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2
      ~occasion:[ Recipe.Lunch; Recipe.Dinner ]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        100,
        "No flavor preference specified | No time preference specified | Works \
         for lunch, dinner" );
    ]
  in
  let ranked = Scoring.rank occ_only_weights answers [ feta ] in
  check_ranking expected ranked

(* ---------------- ADVANCED TIME SCORING: ISOLATED TESTS ------------------ *)
let no_time_preference _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:max_int
      ~serving:2 ~occasion:[]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        0,
        "No flavor preference specified | No time preference specified | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank adv_time_weights answers [ feta ] in
  check_ranking expected ranked

let recipe_overtime _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:5 ~serving:2
      ~occasion:[]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        0,
        "No flavor preference specified | Cook time over 5 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank adv_time_weights answers [ feta ] in
  check_ranking expected ranked

let time_match_exact _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:35 ~serving:2
      ~occasion:[]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        100,
        "No flavor preference specified | Finishes cooking in 35 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank adv_time_weights answers [ feta ] in
  check_ranking expected ranked

let uses_half_time _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:70 ~serving:2
      ~occasion:[]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        125,
        "No flavor preference specified | Finishes cooking in 35 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank adv_time_weights answers [ feta ] in
  check_ranking expected ranked

let less_than_half_time _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:100 ~serving:2
      ~occasion:[]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        132,
        "No flavor preference specified | Finishes cooking in 35 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank adv_time_weights answers [ feta ] in
  check_ranking expected ranked

let over_half_time _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:40 ~serving:2
      ~occasion:[]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        106,
        "No flavor preference specified | Finishes cooking in 35 minutes | No \
         occasions specified" );
    ]
  in
  let ranked = Scoring.rank adv_time_weights answers [ feta ] in
  check_ranking expected ranked

(* -------- RANKING TESTS (PART 2): THREE CATEGORIES, EQUAL WEIGHTS -------- *)

let score_all_cats _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:60 ~serving:2
      ~occasion:[ Recipe.Lunch; Recipe.Breakfast ]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      ( feta,
        73,
        "No flavor preference specified | Finishes cooking in 35 minutes | \
         Works for lunch" );
    ]
  in
  let ranked = Scoring.rank include_all_weights answers [ feta ] in
  check_ranking expected ranked

let both_same_all_cats _ =
  let answers =
    Answers.make ~flavor:None ~allergens:[] ~restrict:[] ~time:60 ~serving:2
      ~occasion:[ Recipe.Lunch; Recipe.Party ]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let matcha = get_recipe "Matcha Cookies" in
  let expected =
    [
      ( feta,
        73,
        "No flavor preference specified | Finishes cooking in 35 minutes | \
         Works for lunch, party" );
      ( matcha,
        73,
        "No flavor preference specified | Finishes cooking in 35 minutes | \
         Works for party" );
    ]
  in
  let ranked = Scoring.rank include_all_weights answers [ feta; matcha ] in
  check_ranking expected ranked

let first_better_all_cats _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:60 ~serving:2
      ~occasion:[ Recipe.Lunch; Recipe.Party ]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let vodka = get_recipe "Penne alla Vodka" in
  let expected =
    [
      ( feta,
        106,
        "Savory | Finishes cooking in 35 minutes | Works for lunch, party" );
      ( vodka,
        104,
        "Savory | Finishes cooking in 45 minutes | Works for lunch, party" );
    ]
  in
  let ranked = Scoring.rank include_all_weights answers [ feta; vodka ] in
  check_ranking expected ranked

let snd_better_all_cats _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:60 ~serving:2
      ~occasion:[ Recipe.Lunch; Recipe.Party ]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let vodka = get_recipe "Penne alla Vodka" in
  let expected =
    [
      ( feta,
        106,
        "Savory | Finishes cooking in 35 minutes | Works for lunch, party" );
      ( vodka,
        104,
        "Savory | Finishes cooking in 45 minutes | Works for lunch, party" );
    ]
  in
  let ranked = Scoring.rank include_all_weights answers [ vodka; feta ] in
  check_ranking expected ranked

let time_order_reversed _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:60 ~serving:2
      ~occasion:[ Recipe.Lunch; Recipe.Party ]
  in
  let feta = get_recipe "Feta Tomato Pasta" in
  let vodka = get_recipe "Penne alla Vodka" in
  let potato = get_recipe "Stir-Fried Shredded Potatoes" in
  let expected =
    [
      (potato, 111, "Savory | Finishes cooking in 20 minutes | Works for lunch");
      ( feta,
        106,
        "Savory | Finishes cooking in 35 minutes | Works for lunch, party" );
      ( vodka,
        104,
        "Savory | Finishes cooking in 45 minutes | Works for lunch, party" );
    ]
  in
  let ranked =
    Scoring.rank include_all_weights answers [ vodka; feta; potato ]
  in
  check_ranking expected ranked

let some_same_scores_all_cats _ =
  let answers =
    Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[] ~restrict:[]
      ~time:60 ~serving:2 ~occasion:[ Recipe.Party ]
  in
  let chicken = get_recipe "Scallion Chicken" in
  let matcha = get_recipe "Matcha Cookies" in
  let feta = get_recipe "Feta Tomato Pasta" in
  let expected =
    [
      (feta, 106, "Savory | Finishes cooking in 35 minutes | Works for party");
      ( matcha,
        73,
        "Does not match flavor preference | Finishes cooking in 35 minutes | \
         Works for party" );
      ( chicken,
        73,
        "Savory | Finishes cooking in 35 minutes | Does not meet specified \
         occasions" );
    ]
  in
  let ranked =
    Scoring.rank include_all_weights answers [ matcha; chicken; feta ]
  in
  check_ranking expected ranked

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

let score_occasions_isolated_tests_suite =
  "Tests the scoring for the occasion category, isolated from flavor and time \
   by setting the weights for both categories to 0."
  >::: [
         "If the user does not list any occasion preferences, the occasion \
          category receives a score of 0 and the appropriate reason"
         >:: no_occasion_preference;
         "Given a single occasion preference and a recipe that does not match \
          the occasion, the occasion category receives a score of 0 with the \
          appropriate reason" >:: single_occ_no_match;
         "Given a single occasion preference and a recipe with exactly one \
          occasion, if the occasions match, the occasion category receives a \
          score of 100 with the appropriate reason" >:: single_occ_match_exact;
         "Given a single occasion preference, a recipe with multiple occasions \
          that includes the user's occasion should recieve a score of 100 with \
          the appropriate reason" >:: single_occ_match_extra;
         "Given two preferred occasions, a recipe that does not include the \
          preferred occasions should recieve a score of 0 with the appropriate \
          reason" >:: two_occs_no_match;
         "Given two preferred occasions, a recipe that includes only the first \
          occasion should recieve a score of 100 with the appropriate \
          reasoning" >:: two_occs_match_first;
         "Given two preferred occasions, a recipe that includes only the \
          second occasion should recieve a score of 100 with the appropriate \
          reasoning" >:: two_occs_match_snd;
         "Given two preferred occasions, a recipe that includes both occasions \
          should recieve a score of 100 with the appropriate reasoning"
         >:: two_occs_match_both_exact;
         "Given two preferred occasions, a recipe that includes both occasions \
          but also works for other occasions should still receive a score of \
          100 with the appropriate reasoning" >:: two_occs_match_both_extra;
       ]

let adv_time_scoring_tests_suite =
  "Tests the updated scoring and bonus point system for the time category, \
   isolated from flavor and occasion by setting the weights for both \
   categories to 0."
  >::: [
         "If the user does not list any time preference, the time category \
          receives a score of 0 with the appropriate reasoning"
         >:: no_time_preference;
         "If the user's preferred cook time is less than the recipe's cook \
          time, the recipe should receive a score of 0 with the appropriate \
          reasoning" >:: recipe_overtime;
         "If the user's preferred cook time is exactly equal to the recipe's \
          cook time, the recipe should receive a score of 100 with the \
          appropriate reasoning" >:: time_match_exact;
         "If the recipe's cook time is exactly half of the user's time limit, \
          the recipe should receive a score of 125 with the appropriate \
          reasoning" >:: uses_half_time;
         "When compared to a non-infinite time preference, a recipe that is \
          under half the time limit is given the appropriate score"
         >:: less_than_half_time;
         "When compared to a non-infinite time preference, a recipe that is \
          under the total time limit but over half of it is given the \
          appropriate score" >:: over_half_time;
       ]

let rank_tests_ms3_suite =
  "Ranking test suits for MS3. Tests ranking functionalities for one and \
   multiple recipes that are scored in all three categories: flavor, time, and \
   occasion."
  >::: [
         "Ranking a single recipe returns the correct total score with the \
          appropriate reasoning" >:: score_all_cats;
         "Ranking two recipes with the same score returns both scored recipes \
          in the same order they were passed in with the appropriate reasoning"
         >:: both_same_all_cats;
         "Ranking two recipes in which the first recipe has a higher score \
          than the second returns both scored recipes in the same order with \
          the appropriate reasoning" >:: first_better_all_cats;
         "Ranking two recipes in which the second recipe has a higher score \
          than the first returns the recipes with the second one in the front \
          with the correct reasoning" >:: snd_better_all_cats;
         "Given a list of recipes with the same scores in occasion and flavor, \
          but are arranged in descending order for cook time, ranking returns \
          the scored recipes with time sorted in ascending order"
         >:: time_order_reversed;
         "Given a list of recipes with some having the same score, ranking \
          returns the scored recipes in the proper order with the appropriate \
          reasons" >:: some_same_scores_all_cats;
       ]

let _ =
  run_test_tt_main
    ("Tests"
    >::: [
           filter_tests_suite;
           rank_tests_ms2_suite;
           score_occasions_isolated_tests_suite;
           adv_time_scoring_tests_suite;
           rank_tests_ms3_suite;
         ])
