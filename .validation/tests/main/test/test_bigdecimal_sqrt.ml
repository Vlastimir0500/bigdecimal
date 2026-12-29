open! Core

(* An exact result is always fine. Otherwise [r] is a multiple of 10^-d nearest to sqrt(t)
   iff [r * 10^d] is an integer and (r - 10^-d / 2)^2 <= t <= (r + 10^-d / 2)^2. All of
   this is exact rational arithmetic. *)
let is_nearest t r ~decimals_precision:d =
  let open Bignum.O in
  let t = Bigdecimal.to_bignum t in
  let r = Bigdecimal.to_bignum r in
  let scale = Bignum.(of_int 10 ** d) in
  let half = Bignum.(one / (of_int 2 * scale)) in
  let low = r - half in
  let square x = x * x in
  square r = t
  || (Bigint.equal (Bignum.den_as_bigint (r * scale)) Bigint.one
      && (low <= Bignum.zero || square low <= t)
      && t <= square (r + half))
;;

let%expect_test "sqrt 70" =
  (* sqrt(70) = 8.366600265340755479781720257851... *)
  let test t =
    print_endline (Bigdecimal.to_string_no_sn (Bigdecimal.sqrt (Bigdecimal.of_string t)))
  in
  test "70";
  test "91";
  [%expect
    {|
    8.366600265340755
    9.539392014169456
    |}]
;;

let%expect_test "sqrt rounds to the nearest representable value" =
  List.iter [ 0; 1; 2; 5; 15; 16; 30 ] ~f:(fun decimals_precision ->
    let wrong =
      List.concat_map [ 0; -1; -3; 7 ] ~f:(fun power_of_ten ->
        List.init 2000 ~f:(fun n ->
          Bigdecimal.scale_by (Bigdecimal.of_int (n + 1)) ~power_of_ten))
      |> List.filter ~f:(fun t ->
        not (is_nearest t (Bigdecimal.sqrt ~decimals_precision t) ~decimals_precision))
    in
    if not (List.is_empty wrong)
    then
      print_s
        [%message
          ""
            (decimals_precision : int)
            ~wrong:(List.length wrong : int)
            ~first:(List.take wrong 5 : Bigdecimal.t list)]);
  [%expect {| |}]
;;

let%expect_test "sqrt of a value beyond the range of floats" =
  let t = Bigdecimal.of_string "2e400" in
  print_s
    [%sexp
      (Or_error.try_with (fun () ->
         is_nearest t (Bigdecimal.sqrt t) ~decimals_precision:15)
       : bool Or_error.t)];
  [%expect {| (Ok true) |}]
;;
