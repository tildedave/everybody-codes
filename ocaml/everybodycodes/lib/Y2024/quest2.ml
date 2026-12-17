open Base

let parse_problem l =
  match l with
  | [ l1; _; l3 ] ->
      ( String.split ~on:',' @@ List.nth_exn (String.split ~on:':' l1) 1,
        String.split ~on:' ' l3 )
  | _ -> failwith "invalid input"

let%test_unit "parse_problem" =
  [%test_result: string list * string list]
    (parse_problem
       [
         "WORDS:THE,OWE,MES,ROD,HER";
         "";
         "AWAKEN THE POWER ADORNED WITH THE FLAMES BRIGHT IRE";
       ])
    ~expect:
      ( [ "THE"; "OWE"; "MES"; "ROD"; "HER" ],
        [
          "AWAKEN";
          "THE";
          "POWER";
          "ADORNED";
          "WITH";
          "THE";
          "FLAMES";
          "BRIGHT";
          "IRE";
        ] )

let part1 l =
  let words, strs = parse_problem l in
  List.sum
    (module Int)
    ~f:(fun w ->
      List.count ~f:(fun s -> String.is_substring ~substring:w s) strs)
    words

let%test_unit "part1 (given)" =
  [%test_result: int]
    (part1
       [
         "WORDS:THE,OWE,MES,ROD,HER";
         "";
         "AWAKEN THE POWER ADORNED WITH THE FLAMES BRIGHT IRE";
       ])
    ~expect:4

let%test_unit "part1 (given, 2)" =
  [%test_result: int]
    (part1
       [
         "WORDS:THE,OWE,MES,ROD,HER";
         "";
         "THE FLAME SHIELDED THE HEART OF THE KINGS";
       ])
    ~expect:3

let%test_unit "part1 (given, 3)" =
  [%test_result: int]
    (part1 [ "WORDS:THE,OWE,MES,ROD,HER"; ""; "POWE PO WER P OWE R" ])
    ~expect:2

let%test_unit "part1 (given, 4)" =
  [%test_result: int]
    (part1 [ "WORDS:THE,OWE,MES,ROD,HER"; ""; "THERE IS THE END" ])
    ~expect:3

let part2 _ = 1
let part3 _ = 1
