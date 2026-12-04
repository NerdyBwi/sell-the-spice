open OUnit2
open SpiceLib

let pint = string_of_int
let rng seed = Random.State.make [| seed |]
let quick_study = Cards.make_card "Quick Study" 0 [ (Cards.Draw, 2) ]

(* ---------- make_card and getters ---------- *)

let make_card_tests =
  [
    ( "name is kept" >:: fun _ ->
      assert_equal ~printer:Fun.id "Quick Study" (Cards.get_card_name quick_study)
    );
    ( "energy is kept" >:: fun _ ->
      assert_equal ~printer:pint 0 (Cards.get_card_energy quick_study) );
    ( "draw effect is kept" >:: fun _ ->
      assert_equal [ (Cards.Draw, 2) ] (Cards.get_card_effect quick_study) );
    ( "several effects keep their order" >:: fun _ ->
      let c = Cards.make_card "Combo" 2 [ (Cards.Attack, 3); (Cards.Draw, 1) ] in
      assert_equal [ (Cards.Attack, 3); (Cards.Draw, 1) ] (Cards.get_card_effect c)
    );
    ( "same arguments give equal cards" >:: fun _ ->
      assert_equal quick_study
        (Cards.make_card "Quick Study" 0 [ (Cards.Draw, 2) ]) );
  ]

(* ---------- generate_card ---------- *)

let generate_card_tests =
  [
    ( "same seed gives same card" >:: fun _ ->
      assert_equal
        (Cards.generate_card Cards.Common (rng 42))
        (Cards.generate_card Cards.Common (rng 42)) );
    ( "every rarity gives a card with effects" >:: fun _ ->
      List.iter
        (fun r ->
          let c = Cards.generate_card r (rng 1) in
          assert_bool "no effects" (Cards.get_card_effect c <> []))
        [ Cards.Common; Cards.Uncommon; Cards.Rare ] );
  ]

let () =
  run_test_tt_main ("Cards" >::: make_card_tests @ generate_card_tests)
