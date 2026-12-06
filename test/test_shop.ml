open OUnit2
open SpiceLib

let pint = string_of_int

let find name =
  match Goods.of_name name with
  | Some g -> g
  | None -> failwith ("test setup: no good named " ^ name)

let sell_price_tests =
  [
    ( "plain goods sell for 80% of their price" >:: fun _ ->
      assert_equal ~printer:pint 32 (Shop.sell_price (find "Vanilla"));
      assert_equal ~printer:pint 4 (Shop.sell_price (find "Salt")) );
    ( "sell price is capped at the good's score" >:: fun _ ->
      assert_equal ~printer:pint 24 (Shop.sell_price (find "Saffron")) );
    ( "Spice sells for nothing" >:: fun _ ->
      assert_equal ~printer:pint 0 (Shop.sell_price (find "Spice")) );
    ( "every good sells for less than it costs" >:: fun _ ->
      List.iter
        (fun g ->
          assert_bool (Goods.name g) (Shop.sell_price g < Goods.price g))
        Goods.all );
    ( "shop goods slots use sell_price" >:: fun _ ->
      let player = Player.init_player "Tester" 100 5 100 10 10 in
      let state = Shop.init_shop (Random.State.make [| 7 |]) player in
      List.iter
        (fun i ->
          let g = find (Shop.get_item_name state.Shop.shop i) in
          assert_equal ~printer:(function
            | Some n -> pint n
            | None -> "None")
            (Some (Shop.sell_price g))
            (Shop.get_sell_price state.Shop.shop i))
        [ 3; 4; 5 ] );
  ]

let () = run_test_tt_main ("Shop" >::: sell_price_tests)
