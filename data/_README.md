# Recipe JSON Formating 

## Recipe Files Convention 
A corrently formated recipe file is a json file as such: 
1. Each file is ONE singular recipe 
2. Each json file follows the sequence with the recipes name, flavor,
 allergens, restrictions, occasions, cooking time, servings, ingredients, 
 directions and source. 
 - name, flavor are strings 
 - allergens is a list of possible allergens in the 10 allergens:
 Gluten| Dairy| Meat-meaning red meat| Poultry| Fish| Shellfish| Nuts| Sesame| Eggs| Soy
 - restrictions is a list of dietary/religous restrictions that is follows, the 4 possible 
 cases are: Vegan, Vegetarian, Kosher and Halal
 - occasions is a list of possible occasions the recipe qualifies for, the 6 possible cases are:
 Dinner, Lunch, Breakfast, Snack, Party, Side Dish
 - cooking time is the total time it takes to make the recipe in MINUTES
 