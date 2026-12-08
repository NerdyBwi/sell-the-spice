open OUnit2
open SpiceLib

let pint = string_of_int
let names goods = List.map Goods.name goods

let find name =
  match Goods.of_name name with
  | Some g -> g
  | None -> failwith ("test setup: no good named " ^ name)

(* ---------- Catalog (checks the representation invariant) ---------- *)

let catalog_tests =
  [
    ( "catalog has 11 goods" >:: fun _ ->
      assert_equal ~printer:pint 11 (List.length Goods.all) );
    ( "names are unique" >:: fun _ ->
      let ns = names Goods.all in
      assert_equal ~printer:pint (List.length ns)
        (List.length (List.sort_uniq compare ns)) );
    ( "names are non-empty" >:: fun _ ->
      List.iter
        (fun g -> assert_bool "empty name" (Goods.name g <> ""))
        Goods.all );
    ( "prices positive, scores non-negative" >:: fun _ ->
      List.iter
        (fun g ->
          assert_bool (Goods.name g ^ " price") (Goods.price g > 0);
          assert_bool (Goods.name g ^ " score") (Goods.score g >= 0))
        Goods.all );
  ]

(* ---------- of_name ---------- *)

let of_name_tests =
  [
    ( "finds every good by its own name" >:: fun _ ->
      List.iter
        (fun g -> assert_equal (Some g) (Goods.of_name (Goods.name g)))
        Goods.all );
    ( "unknown name is None" >:: fun _ ->
      assert_equal None (Goods.of_name "Unobtainium") );
    ("empty name is None" >:: fun _ -> assert_equal None (Goods.of_name ""));
    ( "match is case-sensitive" >:: fun _ ->
      assert_equal None (Goods.of_name "saffron") );
  ]

(* ---------- random_selection ---------- *)

let rng seed = Random.State.make [| seed |]

let random_selection_tests =
  [
    ( "same seed gives same selection" >:: fun _ ->
      assert_equal ~printer:(String.concat ", ")
        (names (Goods.random_selection (rng 42) 4))
        (names (Goods.random_selection (rng 42) 4)) );
    ( "returns n goods" >:: fun _ ->
      assert_equal ~printer:pint 3
        (List.length (Goods.random_selection (rng 1) 3)) );
    ( "n = 0 gives empty list" >:: fun _ ->
      assert_equal [] (Goods.random_selection (rng 1) 0) );
    ( "n larger than catalog gives every good" >:: fun _ ->
      let sel = Goods.random_selection (rng 1) 100 in
      assert_equal ~printer:pint (List.length Goods.all) (List.length sel);
      List.iter (fun g -> assert_bool "missing good" (List.mem g sel)) Goods.all
    );
    ( "no duplicates, all from catalog" >:: fun _ ->
      let sel = Goods.random_selection (rng 7) 6 in
      assert_equal ~printer:pint 6 (List.length (List.sort_uniq compare sel));
      List.iter (fun g -> assert_bool "not in all" (List.mem g Goods.all)) sel
    );
    ( "negative n raises Invalid_argument" >:: fun _ ->
      assert_raises (Invalid_argument "Goods.random_selection: negative count")
        (fun () -> Goods.random_selection (rng 1) (-1)) );
  ]

(* ---------- inventory_score ---------- *)

let inventory_score_tests =
  [
    ( "empty inventory is worth 0" >:: fun _ ->
      assert_equal ~printer:pint 0 (Goods.inventory_score [||]) );
    ( "single entry is score * count" >:: fun _ ->
      let saffron = find "Saffron" in
      assert_equal ~printer:pint
        (3 * Goods.score saffron)
        (Goods.inventory_score [| (saffron, 3) |]) );
    ( "sums several entries" >:: fun _ ->
      let salt = find "Salt" and vanilla = find "Vanilla" in
      assert_equal ~printer:pint
        ((5 * Goods.score salt) + (2 * Goods.score vanilla))
        (Goods.inventory_score [| (salt, 5); (vanilla, 2) |]) );
    ( "zero count adds nothing" >:: fun _ ->
      assert_equal ~printer:pint 0
        (Goods.inventory_score [| (find "Clove", 0) |]) );
  ]

(* ---------- to_string ---------- *)

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
  in
  go 0

let to_string_tests =
  [
    ( "mentions name, price and description" >:: fun _ ->
      let g = find "Cardamom" in
      let s = Goods.to_string g in
      assert_bool "name" (contains s (Goods.name g));
      assert_bool "price" (contains s (string_of_int (Goods.price g)));
      assert_bool "description" (contains s (Goods.description g)) );
  ]

(* ---------- Bonuses and rarity ---------- *)

let ppair (a, h) = Printf.sprintf "(%d, %d)" a h

let bonus_tests =
  [
    ( "bonuses are non-negative" >:: fun _ ->
      List.iter
        (fun g ->
          assert_bool (Goods.name g ^ " atk") (Goods.atk_bonus g >= 0);
          assert_bool (Goods.name g ^ " hp") (Goods.hp_bonus g >= 0))
        Goods.all );
    ( "empty inventory has no bonuses" >:: fun _ ->
      assert_equal ~printer:ppair (0, 0) (Goods.inventory_bonuses [||]) );
    ( "bonuses are summed per good and count" >:: fun _ ->
      let saffron = find "Saffron" and salt = find "Salt" in
      let expected =
        ( (2 * Goods.atk_bonus saffron) + (3 * Goods.atk_bonus salt),
          (2 * Goods.hp_bonus saffron) + (3 * Goods.hp_bonus salt) )
      in
      assert_equal ~printer:ppair expected
        (Goods.inventory_bonuses [| (saffron, 2); (salt, 3) |]) );
    ( "zero count adds no bonus" >:: fun _ ->
      assert_equal ~printer:ppair (0, 0)
        (Goods.inventory_bonuses [| (find "Saffron", 0) |]) );
    ( "salt is common" >:: fun _ ->
      assert_equal Goods.Common (Goods.rarity (find "Salt")) );
  ]

(* ---------- Rarity pools in random_selection ---------- *)

let shop seed = Goods.random_selection (rng seed) 3
let seeds n = List.init n (fun i -> i + 1)

let rarity_tests =
  [
    ( "every rarity has at least one good" >:: fun _ ->
      List.iter
        (fun r ->
          assert_bool "empty pool"
            (List.exists (fun g -> Goods.rarity g = r) Goods.all))
        [ Goods.Common; Goods.Uncommon; Goods.Rare ] );
    ( "first two shop goods are Common" >:: fun _ ->
      List.iter
        (fun seed ->
          match shop seed with
          | a :: b :: _ ->
              assert_equal Goods.Common (Goods.rarity a);
              assert_equal Goods.Common (Goods.rarity b)
          | _ -> assert_failure "shop has fewer than 2 goods")
        (seeds 200) );
    ( "third shop good is never Common" >:: fun _ ->
      List.iter
        (fun seed ->
          assert_bool "third good is Common"
            (Goods.rarity (List.nth (shop seed) 2) <> Goods.Common))
        (seeds 200) );
    ( "third shop good is Rare about 20% of the time" >:: fun _ ->
      let rares =
        List.length
          (List.filter
             (fun seed -> Goods.rarity (List.nth (shop seed) 2) = Goods.Rare)
             (seeds 1000))
      in
      assert_bool
        (Printf.sprintf "%d of 1000 were Rare" rares)
        (rares > 120 && rares < 280) );
  ]

(* ---------- Spice and energy ---------- *)

let energy_tests =
  [
    ( "Spice is a 125-gold, 100-score Rare good with +1 energy" >:: fun _ ->
      let spice = find "Spice" in
      assert_equal ~printer:pint 125 (Goods.price spice);
      assert_equal ~printer:pint 100 (Goods.score spice);
      assert_equal Goods.Rare (Goods.rarity spice);
      assert_equal ~printer:pint 1 (Goods.energy_bonus spice) );
    ( "no other good gives energy" >:: fun _ ->
      List.iter
        (fun g ->
          if Goods.name g <> "Spice" then
            assert_equal ~printer:pint 0 (Goods.energy_bonus g))
        Goods.all );
    ( "empty inventory gives no energy" >:: fun _ ->
      assert_equal ~printer:pint 0 (Goods.inventory_energy [||]) );
    ( "zero Spice gives no energy" >:: fun _ ->
      assert_equal ~printer:pint 0
        (Goods.inventory_energy [| (find "Spice", 0) |]) );
    ( "energy does not stack" >:: fun _ ->
      assert_equal ~printer:pint 1
        (Goods.inventory_energy [| (find "Salt", 2); (find "Spice", 3) |]) );
  ]

let () =
  run_test_tt_main
    ("Goods"
    >::: catalog_tests @ of_name_tests @ random_selection_tests
         @ inventory_score_tests @ to_string_tests @ bonus_tests @ rarity_tests
         @ energy_tests)
