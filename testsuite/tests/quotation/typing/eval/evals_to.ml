(* TEST
 flags = "-extension runtime_metaprogramming";
 expect;
*)

#syntax quotations on

(* Test that variables can be given evals-to constraints. *)


(** Basics and examples **)


(* [eval] stub *)
open (struct
  let eval a = Obj.magic a
end : sig
  val eval : 'a expr -> 'a eval
end)
[%%expect{|
val eval : 'a expr -> 'a eval = <fun>
|}]

(* unit-returning stubs *)
let print_int (_ : int) = ()
let print_string (_ : string) = ()
[%%expect{|
val print_int : int -> unit = <fun>
val print_string : string -> unit = <fun>
|}]

(* We can type an unannotated eval *)

let () = print_int (eval <[ 2 + 2 ]>)
[%%expect{|
|}]

let () = print_int (eval <[ "foo" ^ "bar" ]>)  (* type error: int ~/~ string *)
[%%expect{|
Line 1, characters 19-45:
1 | let () = print_int (eval <[ "foo" ^ "bar" ]>)  (* type error: int ~/~ string *)
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "<[string]> eval" = "string"
       but an expression was expected of type "int"
|}]


(* Identity function. Types are constrained to the image of eval *)

let id () = eval <[ fun x -> x ]>
[%%expect{|
val id : unit -> <[$('a) -> $('a)]> eval = <fun>
|}]

let id' (type a) () : a eval -> a eval = id () (* really polymorphic *)
[%%expect{|
val id' : unit -> 'a eval -> 'a eval = <fun>
|}]


(* Cross-stage type scheme *)

let value_or_eval x e = function
  | true -> x
  | false -> eval e
[%%expect{|
val value_or_eval : 'a eval -> 'a expr -> bool -> 'a eval = <fun>
|}]


(* Evaluating a simple polymorphic function *)
let map () = eval <[
    let rec map ~f =
      function
      | [] -> []
      | x :: xs -> f x :: map ~f xs
    in map
  ]>
[%%expect{|
val map : unit -> <[f:($('a) -> $('b)) -> $('a) list -> $('b) list]> eval =
  <fun>
|}]

let map_int () : f:(int -> int) -> int list -> int list = map ()
[%%expect{|
val map_int : unit -> f:(int -> int) -> int list -> int list = <fun>
|}]

let map_int2 ()
  :  f:(int * int -> int * int * int)
  -> (int * int) list
  -> (int * int * int) list
  = map ()
[%%expect{|
val map_int2 :
  unit ->
  f:(int * int -> int * int * int) ->
  (int * int) list -> (int * int * int) list = <fun>
|}]

let map_int2'
    ~(f : int * int -> int * int * int)
    (x : (int * int) list)
  : (int * int * int) list
  = map () ~f x
[%%expect{|
val map_int2' :
  f:(int * int -> int * int * int) ->
  (int * int) list -> (int * int * int) list = <fun>
|}]

let map_int2'' ~f x : (int * int * int) list = map () ~f x
[%%expect{|
val map_int2'' :
  ('a constraint 'a eval = 'a eval as 'c) ('b constraint 'b eval =
    int * int * int).
    f:(<[$('a) eval]> -> <[$('b) eval]>) ->
    <[$('a) list eval]> -> (int * int * int) list =
  <fun>
|}]


(** Evals-to consistency **)


let must_evals_to_unit e = if true then eval e else ()
[%%expect{|
val must_evals_to_unit : ('a constraint 'a eval = unit). 'a expr -> 'a eval =
  <fun>
|}]

let eval1_same e = function
  | true  -> e |> eval |> print_int
  | false -> e |> eval |> print_int
[%%expect{|
val eval1_same : '_weak1 expr -> bool -> unit = <fun>
|}]

let eval1_diff e = function
  | true  -> e |> eval |> print_int
  | false -> e |> eval |> print_string
[%%expect{|
Line 3, characters 13-22:
3 |   | false -> e |> eval |> print_string
                 ^^^^^^^^^
Error: This expression has type "'a eval"
       but an expression was expected of type "string"
       The constraints "'a eval = string" and "'a eval = int"
       have to be compatible.
|}]

let eval2_same e = function
  | true  -> e |> eval |> eval |> print_int
  | false -> e |> eval |> eval |> print_int
[%%expect{|
val eval2_same : '_weak2 expr -> bool -> unit = <fun>
|}]

let eval2_diff e = function
  | true  -> e |> eval |> eval |> print_int
  | false -> e |> eval |> eval |> print_string
[%%expect{|
Line 3, characters 13-30:
3 |   | false -> e |> eval |> eval |> print_string
                 ^^^^^^^^^^^^^^^^^
Error: This expression has type "'a eval"
       but an expression was expected of type "string"
       The constraints "'a eval = string" and "'a eval = int"
       have to be compatible.
|}]

(* bigger example *)

let f () : ('c. 'c eval -> 'b eval -> 'c eval)
        -> 'a eval -> 'b eval -> 'a eval * 'b eval =
  eval <[ fun (f : 'd. 'd -> _ -> 'd) x y -> (f x y, y) ]>
[%%expect{|
Uncaught exception: Stack overflow

|}]


(** Iterating eval **)


let i00 x y = function true -> x | false -> y
[%%expect{|
val i00 : 'a -> 'a -> bool -> 'a = <fun>
|}]


(* 1 eval *)

let i01 x y = function true -> x | false -> eval y
[%%expect{|
val i01 : 'a eval -> 'a expr -> bool -> 'a eval = <fun>
|}]
let i10 x y = function true -> eval x | false -> y
[%%expect{|
val i10 : 'a expr -> 'a eval -> bool -> 'a eval = <fun>
|}]
let i11 x y = function true -> eval x | false -> eval y
[%%expect{|
val i11 :
  'a ('b constraint 'b eval = 'a eval). 'a expr -> 'b expr -> bool -> 'a eval =
  <fun>
|}]

(* 2 evals *)
let i02 x y = function true -> x | false -> eval (eval y)
[%%expect{|
val i02 : '_weak3 eval -> '_weak4 expr -> bool -> '_weak3 eval = <fun>
|}]
let i20 x y = function true -> eval (eval x) | false -> y
[%%expect{|
val i20 : '_weak5 expr -> '_weak6 eval -> bool -> '_weak6 eval = <fun>
|}]
let i12 x y = function true -> eval x | false -> eval (eval y)
[%%expect{|
val i12 : '_weak7 expr -> '_weak8 expr -> bool -> '_weak7 eval = <fun>
|}]
let i21 x y = function true -> eval (eval x) | false -> eval y
[%%expect{|
val i21 :
  ('a constraint 'a eval = '_weak10 eval).
    '_weak9 expr -> 'a expr -> bool -> '_weak10 eval =
  <fun>
|}]
let i22 x y = function true -> eval (eval x) | false -> eval (eval y)
[%%expect{|
val i22 : '_weak11 expr -> '_weak12 expr -> bool -> '_weak13 eval = <fun>
|}]

(* 3 evals *)
let i03 x y = function true -> x | false -> eval (eval (eval y))
[%%expect{|
val i03 : '_weak14 eval -> '_weak15 expr -> bool -> '_weak14 eval = <fun>
|}]
let i33 x y =
  function true -> eval (eval (eval x)) | false -> eval (eval (eval y))
[%%expect{|
val i33 : '_weak16 expr -> '_weak17 expr -> bool -> '_weak18 eval = <fun>
|}]


(** Inclusion checks **)


(* Image of eval *)

module M : sig
  val id : unit -> 'a eval -> 'a eval  (* in image *)
end = struct
  let id () = eval <[ fun x -> x ]>
end
[%%expect{|
module M : sig val id : unit -> 'a eval -> 'a eval end
|}]
module M : sig
  val id : unit -> 'a -> 'a  (* outside image *)
end = struct
  let id () = eval <[ fun x -> x ]>
end
[%%expect{|
module M : sig val id : unit -> 'a -> 'a end
|}]


(* Concretising variables with evals-to constraints *)

module M : sig
  val f : unit -> int
end = struct
  let f () = eval <[ 42 ]>
end
[%%expect{|
module M : sig val f : unit -> int end
|}]

module M : sig
  val f : unit -> string (* type error: int ~/~ string *)
end = struct
  let f () = eval <[ 42 ]>
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f () = eval <[ 42 ]>
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : unit -> <[int]> eval end
       is not included in
         sig val f : unit -> string end
       Values do not match:
         val f : unit -> <[int]> eval
       is not included in
         val f : unit -> string
       The type "unit -> <[int]> eval" is not compatible with the type
         "unit -> string"
       Type "<[int]> eval" = "int" is not compatible with type "string"
|}]

module M : sig
  val f : unit -> 'a  (* obviously unsound *)
end = struct
  let f () = eval <[ 42 ]>
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f () = eval <[ 42 ]>
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : unit -> <[int]> eval end
       is not included in
         sig val f : unit -> 'a end
       Values do not match:
         val f : unit -> <[int]> eval
       is not included in
         val f : unit -> 'a
       The type "unit -> <[int]> eval" is not compatible with the type
         "unit -> 'a"
       Type "<[int]> eval" = "int" is not compatible with type "'a"
       Hint: Did you forget to wrap the expression using "fun () ->"?
|}]

(* Underlying eval : 'a expr -> 'a eval is constrained to 'a eval = int *)

module M = struct
  let f e = function true -> eval e | false -> 42
end
[%%expect{|
module M :
  sig val f : ('a constraint 'a eval = int). 'a expr -> bool -> 'a eval end
|}]

(* compatible *)
module M : sig
  val f : <[int]> expr -> bool -> int
end = struct
  let f e = function true -> eval e | false -> 42
end
[%%expect{|
module M : sig val f : <[int]> expr -> bool -> int end
|}]

(* incompatible, type error: evals-to int ~/~ evals-to string *)
module M : sig
  val f : <[string]> expr -> bool -> string
end = struct
  let f e = function true -> eval e | false -> 42
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f e = function true -> eval e | false -> 42
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f : ('a constraint 'a eval = int). 'a expr -> bool -> 'a eval
         end
       is not included in
         sig val f : <[string]> expr -> bool -> string end
       Values do not match:
         val f : ('a constraint 'a eval = int). 'a expr -> bool -> 'a eval
       is not included in
         val f : <[string]> expr -> bool -> string
       The type "'a expr -> bool -> 'a eval" is not compatible with the type
         "<[string]> expr -> bool -> string"
       Type "<[string]> eval" = "string" is not compatible with type "int"
       The constraint "'a eval = int" has to be satisfied for "'a = <[string]>".
|}]

(* perhaps surprisingly, compatible both ways due to surjectivity of eval *)
module M : sig
  val id : 'a -> 'a
end = struct
  let id : 'b eval -> 'b eval = fun x -> x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let id : 'b eval -> 'b eval = fun x -> x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val id :
             ('b constraint 'b eval = 'b eval as 'a). 'b eval -> 'b eval
         end
       is not included in
         sig val id : 'a -> 'a end
       Values do not match:
         val id : ('b constraint 'b eval = 'b eval as 'a). 'b eval -> 'b eval
       is not included in
         val id : 'a -> 'a
       The type "'a eval -> 'a eval" is not compatible with the type "'b -> 'b"
       Type "'a eval" is not compatible with type "'b"
       The constraints "'a eval = 'b" and "'a eval = 'a eval as 'c"
       have to be compatible.
|}]
module M : sig
  val id : 'a eval -> 'a eval
end = struct
  let id : 'b -> 'b = fun x -> x
end
[%%expect{|
module M : sig val id : 'a eval -> 'a eval end
|}]
