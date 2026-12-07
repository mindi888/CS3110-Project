# Recipe JSON Formatting

## Recipe Files Convention
A correctly formatted recipe file is a JSON file as such:
1. Each file is ONE singular recipe
2. Each JSON file follows the sequence with the recipe's name, flavor,
 allergens, restrictions, occasions, cooking time, servings, ingredients,
 directions and source. All tag values (flavor, allergens, restrictions, occasions) must be
 written in **lowercase**, otherwise the recipe will fail to load.
 - `name` is a string
 - `flavor` is a string, either `sweet` or `savory`
 - `allergens` is a list of possible allergens from the 10 allergens:
 gluten | dairy | meat (meaning red meat) | poultry | fish | shellfish | nuts | sesame | eggs | soy
 - `restrictions` is a list of dietary/religious restrictions that it follows, the 4 possible
 cases are: vegan, vegetarian, kosher and halal 
 - `occasions` is a list of possible occasions the recipe qualifies for, the 7 possible cases are:
 dinner, lunch, breakfast, snack, party, side dish, dessert
 - `cooking_time_min` is an integer: the total time it takes to make the recipe in MINUTES
 - `servings` is an integer and is dependent on the recipe: for baked goods it is the amount it produces, for
 savory dishes it is the estimated number of people that it will serve
 - `ingredients` is an object of named groups, separated by usage, such as wet and dry. Each ingredient is
 in this format: {"item", "amount", "unit"}. Unit follows conventional US Measurements or conventional units for that item, 
 amount is in decimals , and item is the ingredient name. Ingredients that do not have measurements havee unit "".
 Ingredient name are forated with title case.  
 Amount can not equal 0
 - `directions` is a list of strings, in chronological order
 - `image` is the image of the food being made
 - `source` is a URL link of what recipe was used or modified from. Some may say "Jennifer's Personal Recipe"
 as it is from a personal collection

## Tagging Rules
 - Optional ingredients (and ingredients with a listed alternative) do not count toward allergens or restrictions
 - A recipe that uses vanilla extract (not as an optional ingredient) is not tagged halal but is tagged as kosher