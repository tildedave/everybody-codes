open Base

let parse_problem l =
  match l with
  | l1 :: _ :: l3 ->
      (String.split ~on:',' @@ List.nth_exn (String.split ~on:':' l1) 1, l3)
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
        [ "AWAKEN THE POWER ADORNED WITH THE FLAMES BRIGHT IRE" ] )

let part1 l =
  let words, strs = parse_problem l in
  List.sum
    (module Int)
    ~f:(fun w ->
      List.count
        ~f:(fun s -> String.is_substring ~substring:w s)
        (List.concat_map ~f:(String.split ~on:' ') strs))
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

let slice s n =
  let num = String.length s - n + 1 in
  if num < 0 then []
  else
    List.init
      (String.length s - n + 1)
      ~f:(fun p -> String.prefix (String.drop_prefix s p) n)

let%test_unit "slice" =
  [%test_result: string list] (slice "QAQAQ" 3) ~expect:[ "QAQ"; "AQA"; "QAQ" ]

let part2 l =
  let words, strs = parse_problem l in
  let total_count = ref 0 in
  List.iter strs ~f:(fun s ->
      let slen = String.length s in
      let runic_symbols = Hashtbl.create (module Int) in
      for i = 0 to String.length s - 1 do
        if equal_char s.[i] ' ' then ()
        else
          List.iter words ~f:(fun w ->
              let wlen = String.length w in
              if
                i + wlen < slen
                && equal_string (String.sub s ~pos:i ~len:wlen) w
              then
                (* see if s.[i..i + wlen] is equal to this word *)
                for n = 0 to wlen - 1 do
                  Hashtbl.set runic_symbols ~key:(i + n) ~data:1
                done
              else if
                i - wlen + 1 >= 0
                && equal_string
                     (String.sub s ~pos:(i - wlen + 1) ~len:wlen)
                     (String.rev w)
              then
                for n = 0 to wlen - 1 do
                  Hashtbl.set runic_symbols ~key:(i - wlen + 1 + n) ~data:1
                done
              (* see if s.[i - wlen - 1 .. i] is equal to this word *))
      done;
      total_count := !total_count + List.length (Hashtbl.keys runic_symbols));
  !total_count
(* List.sum
    (module Int)
    ~f:(fun w ->
      let wlen = String.length w in
      List.sum
        (module Int)
        ~f:(fun s ->
          wlen
          * (List.count ~f:(equal_string w) (slice s wlen)
            + List.count ~f:(equal_string w) (slice (String.rev s) wlen)))
        strs)
    words *)

let%test_unit "part2 (given, line1)" =
  [%test_result: int]
    (part2
       [
         "WORDS:THE,OWE,MES,ROD,HER,QAQ";
         "";
         "AWAKEN THE POWE ADORNED WITH THE FLAMES BRIGHT IRE";
       ])
    ~expect:15

let%test_unit "part2 (given, line2)" =
  [%test_result: int]
    (part2
       [
         "WORDS:THE,OWE,MES,ROD,HER,QAQ";
         "";
         "THE FLAME SHIELDED THE HEART OF THE KINGS";
       ])
    ~expect:9

let%test_unit "part2 (given, line3)" =
  [%test_result: int]
    (part2 [ "WORDS:THE,OWE,MES,ROD,HER,QAQ"; ""; "POWE PO WER P OWE R" ])
    ~expect:6

let%test_unit "part2 (given, line4)" =
  [%test_result: int]
    (part2 [ "WORDS:THE,OWE,MES,ROD,HER,QAQ"; ""; "THERE IS THE END" ])
    ~expect:7

let%test_unit "part2 (given, line5)" =
  [%test_result: int]
    (part2 [ "WORDS:THE,OWE,MES,ROD,HER,QAQ"; ""; "QAQAQ" ])
    ~expect:5

let%test_unit "part2 (given)" =
  [%test_result: int]
    (part2
       [
         "WORDS:THE,OWE,MES,ROD,HER,QAQ";
         "";
         "AWAKEN THE POWE ADORNED WITH THE FLAMES BRIGHT IRE";
         "THE FLAME SHIELDED THE HEART OF THE KINGS";
         "POWE PO WER P OWE R";
         "THERE IS THE END";
         "QAQAQ";
       ])
    ~expect:42

let part3 _ = 1
