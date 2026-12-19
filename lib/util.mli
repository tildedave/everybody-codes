val concat_ints : int list -> int

type ilist = int list

val show_ilist : int list -> string
val mod_positive : int -> int -> int
val mod_exp : int -> int -> int -> int
val sum_list : int list -> int
val ( -- ) : int -> int -> int list
val set_add_all : ('a, 'b) Base.Set.t -> 'a list -> ('a, 'b) Base.Set.t
val string_to_int_list : ?on:char -> string -> int list
val crt_inductive : (int * int) list -> int
val gcd : int -> int -> int
val lcm : int -> int -> int

module IntPair : sig
  type t = int * int

  val compare : t -> t -> int
  val sexp_of_t : t -> Base.Sexp.t
  val hash : 'a -> int

  val hash_fold_t :
    Ppx_hash_lib.Std.Hash.state -> t -> Ppx_hash_lib.Std.Hash.state
end

module IntPair_Comparator : sig
  type t = int * int

  val compare : t -> t -> int
  val sexp_of_t : t -> Base.Sexp.t
  val hash : 'a -> int

  type comparator_witness = Base.Comparator.Make(IntPair).comparator_witness

  val comparator : (IntPair.t, comparator_witness) Base.Comparator.t
end

type 'a grid = { cells : 'a array array; bounds : int * int }

val to_grid : string list -> char grid
val parse_grid : (char -> 'a) -> string list -> 'a grid
val grid_foldi : 'a grid -> f:(int * int -> 'b -> 'a -> 'b) -> init:'b -> 'b
val grid_at : 'a grid -> int * int -> 'a
val grid_at_opt : 'a grid -> int * int -> 'a option
val grid_neighbors : (int * int) list -> 'a grid -> int * int -> (int * int) list
val grid_cardinal_neighbors : 'a grid -> int * int -> (int * int) list
val grid_diagonal_neighbors : 'a grid -> int * int -> (int * int) list
val grid_all_neighbors : 'a grid -> int * int -> (int * int) list
val grid_all_coords : 'a grid -> (int * int) list
val grid_find : 'a grid -> f:('a -> bool) -> (int * int) option
val grid_find_all :'a  grid -> f:('a -> bool) -> (int * int) list
val grid_to_alist : 'a grid -> ((int * int) * 'a) list
val all_pairs : 'a list -> ('a * 'a) list
val permutations : 'a list -> 'a list list
val char_to_int : char -> int

type tuple = int * int

val equal_tuple : tuple -> tuple -> bool
val compare_tuple : tuple -> tuple -> int
val sexp_of_tuple : tuple -> Base.Sexp.t
val hash_tuple : tuple -> int
val pp_tuple : Format.formatter -> tuple -> unit
val show_tuple : tuple -> string
val tuple_range : tuple -> tuple -> tuple list
val isqrt : int -> int

val hash_fold_tuple :
  Ppx_hash_lib.Std.Hash.state -> tuple -> Ppx_hash_lib.Std.Hash.state
