open Base
open Util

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

let count_runic_symbols l =
  let words, strs = parse_problem l in
  let total_count = ref 0 in
  List.iter strs ~f:(fun s ->
      let slen = String.length s in
      let runic_symbols = Hash_set.create (module Int) in
      for i = 0 to slen - 1 do
        if equal_char s.[i] ' ' then ()
        else
          List.iter words ~f:(fun w ->
              let wlen = String.length w in
              if
                i + wlen <= slen
                && equal_string (String.sub s ~pos:i ~len:wlen) w
              then
                (* see if s.[i..i + wlen] is equal to this word *)
                for n = i to i + wlen - 1 do
                  Hash_set.add runic_symbols n
                done;
              if
                i - wlen + 1 >= 0
                && equal_string
                     (String.sub s ~pos:(i - wlen + 1) ~len:wlen)
                     (String.rev w)
              then
                for n = i - wlen + 1 to i do
                  Hash_set.add runic_symbols n
                done
              (* see if s.[i - wlen - 1 .. i] is equal to this word *))
      done;
      total_count := !total_count + Hash_set.length runic_symbols);
  !total_count

let part2 = count_runic_symbols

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

let count_grid_runic_symbols l =
  let words, strs = parse_problem l in
  let g = to_grid strs in
  let xmax, _ = g.bounds in
  let all_in_grid cl =
    cl
    |> List.find ~f:(fun c -> Option.is_none @@ grid_at_opt g c)
    |> Option.is_none
  in
  let coord_woords cl = cl |> List.map ~f:(grid_at g) |> String.of_char_list in
  let hset = Hash_set.create (module IntPair_Comparator) in
  List.iter
    ~f:(fun w ->
      let wrev = String.rev w in
      let wlen = String.length w in
      List.iter
        ~f:(fun (x, y) ->
          let right_coords, left_coords, down_coords, up_coords =
            ( List.init wlen ~f:(fun n -> ((x + n) % xmax, y)),
              List.init wlen ~f:(fun n -> (mod_positive (x - n) xmax, y)),
              List.init wlen ~f:(fun n -> (x, y + n)),
              List.init wlen ~f:(fun n -> (x, y - n)) )
          in
          (* Stdio.printf "%s %s %s\n"
            (show_tuple (x, y))
            (coord_woords right_coords)
            (coord_woords left_coords); *)
          if
            List.mem [ w; wrev ] (coord_woords right_coords) ~equal:equal_string
          then List.iter ~f:(Hash_set.add hset) right_coords;
          if List.mem [ w; wrev ] (coord_woords left_coords) ~equal:equal_string
          then List.iter ~f:(Hash_set.add hset) left_coords;
          if
            all_in_grid up_coords
            && List.mem [ w; wrev ] (coord_woords up_coords) ~equal:equal_string
          then List.iter ~f:(Hash_set.add hset) up_coords;
          if
            all_in_grid down_coords
            && List.mem [ w; wrev ] (coord_woords down_coords)
                 ~equal:equal_string
          then List.iter ~f:(Hash_set.add hset) down_coords)
        (grid_all_coords g))
    words;
  Hash_set.length hset

let part3 = count_grid_runic_symbols

let%test_unit "part3 (given)" =
  [%test_result: int]
    (part3
       [ "WORDS:THE,OWE,MES,ROD,RODEO"; ""; "HELWORLT"; "ENIGWDXL"; "TRODEOAL" ])
    ~expect:10
