open Recipebook

val create_tables : unit -> unit
(** [create_tables ()] creates the table used to store usernames and preferences
    if it does not already exist. *)

val user_exists : string -> bool
(** [user_exists username] returns [true] if [username] exists in the database
    and [false] otherwise. *)

val create_user : string -> unit
(** [create_user username] creates a new user with [username] if that username
    does not already exist. *)

val get_or_create_user : string -> unit
(** [get_or_create_user username] creates [username] if it does not already
    exist. Otherwise it does nothing. *)

val save_preferences : string -> Answers.answers -> unit
(** [save_preferences username answers] saves [answers] as the preferences
    associated with [username]. *)

val delete_user : string -> unit
(** [delete_user username] removes [username] and their saved preferences from
    the database. If [username] does not exist, it does nothing. *)

val load_preferences : string -> Answers.answers option
(** [load_preferences username] returns the saved preferences associated with
    [username], or [None] if no saved preferences exist. *)

val save_recipe : string -> string -> unit
(** [save_recipe username recipe_name] saves [recipe_name] for [username]. If
    that recipe is already saved by the user, the database is unchanged. *)

val remove_saved_recipe : string -> string -> unit
(** [remove_saved_recipe username recipe_name] removes [recipe_name] from
    [username]'s saved recipes. If the recipe is not currently saved, the
    database is unchanged. *)

val load_saved_recipes : string -> string list
(** [load_saved_recipes username] returns the names of all recipes saved by
    [username]. If the user has no saved recipes, it returns the empty list. *)
