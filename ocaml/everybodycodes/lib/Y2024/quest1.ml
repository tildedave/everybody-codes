open Base

let potion_cost ch =
  match ch with
  | 'A' -> 0
  | 'B' -> 1
  | 'C' -> 3
  | 'D' -> 5
  | _ -> failwith (String.append "invalid: " @@ String.of_char ch)

let fight chunk_size s =
  String.to_list s
  |> List.chunks_of ~length:chunk_size
  |> List.fold ~init:0 ~f:(fun n l ->
      let parse_bug ch = if equal_char ch 'x' then None else Some ch in
      let bugs = List.filter_opt @@ List.map ~f:parse_bug l in
      List.fold
        ~init:
          (n
          +
          match List.length bugs with
          | 0 -> 0
          | 1 -> 0
          | 2 -> 2
          | 3 -> 6
          | _ -> failwith "invalid chunk size")
        ~f:(fun n ch -> n + potion_cost ch)
        bugs)

let part1 = fight 1
let part2 = fight 2
let part3 = fight 3
let%test_unit "part1 (given)" = [%test_result: int] (part1 "ABBAC") ~expect:5

let%test_unit "part2 (given)" =
  [%test_result: int] (part2 "AxBCDDCAxD") ~expect:28

let%test_unit "part3 (given)" =
  [%test_result: int] (part3 "xBxAAABCDxCC") ~expect:30
