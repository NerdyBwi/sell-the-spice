type encounter =
  | Fight
  | Shop

type game_state = {
  stage : int;
  player : Player.t;
  rng : Random.State.t;
  combats_in_row : int;
  previous_was_shop : bool;
}

val max_stages : int
val choose_encounter : Random.State.t -> encounter
val next_encounter : game_state -> encounter

val start_game : int -> string -> unit
(** Runs the MS2 game demo using [seed] for randomness and [name] for the
    player's merchant name. The demo runs the starting shop and first battle,
    then displays the final report. *)
