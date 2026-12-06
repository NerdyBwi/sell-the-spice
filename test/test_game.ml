open OUnit2
open SpiceLib

let make_player () = Player.init_player "Test Merchant" 100 5 45 10 10

let state ?(stage = 2) ?(combats_in_row = 0) ?(previous_was_shop = false)
    ?(seed = 42) () =
  {
    Game.stage;
    player = make_player ();
    rng = Random.State.make [| seed |];
    combats_in_row;
    previous_was_shop;
  }

let test_stage_1_is_combat _ =
  assert_equal Game.Fight (Game.next_encounter (state ~stage:1 ()))

let test_shop_is_followed_by_combat _ =
  assert_equal Game.Fight
    (Game.next_encounter (state ~stage:4 ~previous_was_shop:true ()))

let test_three_consecutive_combats_force_shop _ =
  assert_equal Game.Shop
    (Game.next_encounter (state ~stage:5 ~combats_in_row:3 ()))

let test_stage_7_prevents_fourth_combat _ =
  assert_equal Game.Shop
    (Game.next_encounter (state ~stage:7 ~combats_in_row:2 ()))

let test_stage_8_is_combat _ =
  assert_equal Game.Fight
    (Game.next_encounter (state ~stage:8 ~combats_in_row:3 ()))

let test_stage_9_is_shop _ =
  assert_equal Game.Shop
    (Game.next_encounter (state ~stage:9 ~combats_in_row:0 ()))

let test_stage_10_is_boss_combat _ =
  assert_equal Game.Fight
    (Game.next_encounter (state ~stage:10 ~previous_was_shop:true ()))

let test_random_roll_is_approximately_30_70 _ =
  let rng = Random.State.make [| 42 |] in
  let shops = ref 0 in
  for _ = 1 to 1000 do
    match Game.choose_encounter rng with
    | Game.Shop -> incr shops
    | Game.Fight -> ()
  done;
  assert_bool
    (Printf.sprintf "expected roughly 30%% shops, got %d/1000" !shops)
    (!shops >= 200 && !shops <= 400)

let test_unforced_stage_uses_seeded_roll _ =
  let actual = Game.next_encounter (state ~stage:2 ~seed:1234 ()) in
  let expected = Game.choose_encounter (Random.State.make [| 1234 |]) in
  assert_equal expected actual

let suite =
  "game progression tests"
  >::: [
         "stage 1 combat" >:: test_stage_1_is_combat;
         "shop followed by combat" >:: test_shop_is_followed_by_combat;
         "three combats force shop"
         >:: test_three_consecutive_combats_force_shop;
         "stage 7 prevents fourth combat"
         >:: test_stage_7_prevents_fourth_combat;
         "stage 8 combat" >:: test_stage_8_is_combat;
         "stage 9 shop" >:: test_stage_9_is_shop;
         "stage 10 boss combat" >:: test_stage_10_is_boss_combat;
         "30/70 random roll" >:: test_random_roll_is_approximately_30_70;
         "unforced stage uses seeded roll"
         >:: test_unforced_stage_uses_seeded_roll;
       ]

let () = run_test_tt_main suite
