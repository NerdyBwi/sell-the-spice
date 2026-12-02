open OUnit2
open SpiceLib

let make_rng () = Random.State.make [| 42 |]
let make_player () = Player.init_player "Test Player" 100 10 50 10 10
let make_enemy () = Enemies.make_enemy "Goblin" 30 5 10 6

let get_enemy state =
  match Combat.get_enemies state with
  | [] -> assert_failure "No enemies"
  | h :: t -> h

let make_combat () =
  let player = make_player () in

  Combat.init_combat (make_rng ()) player [ make_enemy () ]
