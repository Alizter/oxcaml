(* TEST
 flags = "-extension runtime_metaprogramming";
 expect;
*)

#syntax quotations on

(* Test that eval correctly maps concrete types across stages. *)

(** Basics **)

let f (x : <[int]> eval) : int = x
[%%expect {|
val f : <[int]> eval -> int = <fun>
|}]

let f (x : <[string]> eval) : string = x
[%%expect {|
val f : <[string]> eval -> string = <fun>
|}]

let f (x : <[int]> eval) : string = x
[%%expect {|
Line 1, characters 36-37:
1 | let f (x : <[int]> eval) : string = x
                                        ^
Error: This expression has type "<[int]> eval" = "int"
       but an expression was expected of type "string"
|}]


(** Basics with expression-level eval **)

(* [eval] stub *)
open (struct
  let eval = Obj.magic
end : sig
  val eval : 'a expr -> 'a eval
end)
[%%expect {|
val eval : 'a expr -> 'a eval = <fun>
|}]

let f (x : <[int]> expr) : int = eval x
[%%expect {|
val f : <[int]> expr -> int = <fun>
|}]

let f (x : <[string]> expr) : string = eval x
[%%expect {|
val f : <[string]> expr -> string = <fun>
|}]

let f (x : <[int]> expr) : string = eval x (* type error: int ~/~ string *)
[%%expect {|
Line 1, characters 36-42:
1 | let f (x : <[int]> expr) : string = eval x (* type error: int ~/~ string *)
                                        ^^^^^^
Error: This expression has type "<[int]> eval" = "int"
       but an expression was expected of type "string"
|}]


(** Type formers **)

(* Type constructors *)
let f (x : <[$('a) list]> expr) : 'a eval list = eval x
[%%expect {|
val f :
  ('a constraint 'a eval = 'a eval as 'b).
    <[$('a) list]> expr -> 'a eval list =
  <fun>
|}]

let f (x : <[($('a), $('b)) Either.t]> expr)
    : ('a eval, 'b eval) Either.t = eval x
[%%expect {|
val f :
  ('a constraint 'a eval = 'a eval as 'c) ('b constraint 'b eval =
    'b eval as 'd).
    <[($('a), $('b)) Either.t]> expr -> ('a eval, 'b eval) Either.t =
  <fun>
|}]

(* Tuples *)
let f (x : <[$('a) * $('b) * $('c)]> expr)
    : 'a eval * 'b eval * 'c eval = eval x
[%%expect {|
val f :
  ('a constraint 'a eval = 'a eval as 'd) ('b constraint 'b eval =
    'b eval as 'e) ('c constraint 'c eval = 'c eval as 'f).
    <[$('a) * $('b) * $('c)]> expr -> 'a eval * 'b eval * 'c eval =
  <fun>
|}]

(* Unboxed tuples *)
let f (x : <[#($('a) * $('b) * $('c))]> expr)
    : #('a eval * 'b eval * 'c eval) = eval x
[%%expect {|
val f :
  ('a constraint 'a eval = 'a eval as 'd) ('b constraint 'b eval =
    'b eval as 'e) ('c constraint 'c eval = 'c eval as 'f).
    <[#($('a) * $('b) * $('c))]> expr -> #('a eval * 'b eval * 'c eval) =
  <fun>
|}]

(* Objects *)
let f (x : <[ <a: $('a); b: $('b)> ]> expr)
    : <a: 'a eval; b: 'b eval> = eval x
[%%expect {|
Uncaught exception: Stack overflow

|}]
(* Objects with polymorphic methods *)
let f (x : <[ <a: 'c. 'c -> $('a); b: 'd. 'd -> $('b)> ]> expr)
    : <a: 'c. 'c eval -> 'a eval; b: 'd. 'd eval -> 'b eval> = eval x
[%%expect {|
val f :
  ('e : any) ('f : any) ('a : any) ('b : any).
    <[< a : 'c. 'c -> $('e); b : 'd. 'd -> $('f) >]> expr ->
    < a : 'c. 'c eval -> <['a]> eval; b : 'd. 'd eval -> <['b]> eval > =
  <fun>
|}, Principal{|
val f :
  ('e : any) ('f : any) ('a : any) ('b : any).
    <[< a : 'c. 'c -> 'e; b : 'd. 'd -> 'f >]> expr ->
    < a : 'c. 'c eval -> <['a]> eval; b : 'd. 'd eval -> <['b]> eval > =
  <fun>
|}]

(* Quotes *)
(* indirection with [expr] is fine, as it is injective *)
let f (x : <[ <[int]> ]> eval expr) : <[int]> expr = x
[%%expect {|
val f : <[<[int]>]> eval expr -> <[int]> expr = <fun>
|}]
let f (x : <[ <[ <[int]> ]> ]> eval eval expr) : <[int]> expr = x
[%%expect {|
val f : <[<[<[int]>]>]> eval eval expr -> <[int]> expr = <fun>
|}]
let f (x : <[ <[ <[ <[int]> ]> ]> ]> eval eval eval expr) : <[int]> expr = x
[%%expect {|
val f : <[<[<[<[int]>]>]>]> eval eval eval expr -> <[int]> expr = <fun>
|}]
let f (x : <[ <[ <[int]> ]> ]> eval eval eval) : int = x
[%%expect {|
val f : <[<[<[int]>]>]> eval eval eval -> int = <fun>
|}]

(* Splices *)
let f (x : <[ $('a) ]> expr) : 'a eval = eval x (* obviously *)
[%%expect {|
val f : 'b ('a constraint 'a eval = 'b eval). 'a expr -> 'a eval = <fun>
|}, Principal{|
val f :
  ('c constraint 'c eval = 'c eval as 'b) ('a constraint 'a eval = 'b).
    'a expr -> 'a eval =
  <fun>
|}]
let f (x : <[ $('a) eval ]>) : 'a eval = x
[%%expect {|
val f : 'b ('a constraint 'a eval = 'b eval). <[$('a) eval]> -> 'a eval =
  <fun>
|}]

(* Evals *)
(* also tests that we cancel the quotes & splices *)
let f (x : <[ $('a) eval ]> expr) : 'a eval eval = eval x
[%%expect {|
val f :
  'b ('c constraint 'c eval = 'b eval eval) ('a constraint 'a eval = 'c).
    <[$('a) eval]> expr -> 'a eval eval =
  <fun>
|}, Principal{|
val f :
  ('c constraint 'c eval = '_weak1 eval eval as 'b) ('d constraint 'd eval =
    '_weak1 eval eval) ('a constraint 'a eval = 'd).
    <[$('a) eval]> expr -> 'a eval eval =
  <fun>
|}]
let f (x : <[ $('a) eval ]> eval) : 'a eval eval = x
[%%expect {|
val f :
  'b ('c constraint 'c eval = 'b eval eval) ('a constraint 'a eval = 'c).
    <[$('a) eval]> eval -> 'a eval eval =
  <fun>
|}]
let f (x : <[ <[ $($('a)) eval ]> eval ]> eval) : 'a eval eval eval = x
[%%expect {|
val f :
  'b ('c constraint 'c eval = 'b eval eval eval) ('d constraint 'd eval = 'c)
    ('a constraint 'a eval = 'd).
    <[<[$($('a)) eval]> eval]> eval -> 'a eval eval eval =
  <fun>
|}]
let f (x : <[ <[ <[ $($($('a))) eval ]> eval ]> eval ]> eval)
    : 'a eval eval eval eval = x
[%%expect {|
val f :
  'b ('c constraint 'c eval = 'b eval eval eval eval) ('d
    constraint 'd eval = 'c) ('e constraint 'e eval = 'd) ('a
    constraint 'a eval = 'e).
    <[<[<[$($($('a))) eval]> eval]> eval]> eval -> 'a eval eval eval eval =
  <fun>
|}]

(* Polymorphic variants *)
let f (x : <[[ `A of $('a) | `B of $('b) | `C ]]> expr)
    : [ `A of 'a eval | `B of 'b eval | `C ] = eval x
[%%expect {|
val f :
  ('a constraint 'a eval = 'a eval as 'c) 'd ('b constraint 'b eval =
    'd eval).
    <[[ `A of $('a) | `B of $('b) | `C ]]> expr ->
    [ `A of 'a eval | `B of 'b eval | `C ] =
  <fun>
|}, Principal{|
Uncaught exception: Stack overflow

|}]
let f (x : <[[> `A of $('a) | `B of $('b) | `C | `D ]]> expr)
    : [> `A of 'a eval | `B of 'b eval | `C ] = eval x
[%%expect {|
Line 1:
Error: Values do not match:
         val f :
           ('a constraint 'a eval = 'a eval as 'd) ('b constraint 'b eval =
             'b eval as 'e).
             <[[> `A of $('a) | `B of $('b) | `C | `D ] as 'c]> expr -> 'c
       is not included in
         val f :
           ('a constraint 'a eval = 'a eval as 'd) ('b constraint 'b eval =
             'b eval as 'e).
             <[[> `A of $('a) | `B of $('b) | `C | `D ] as 'c]> expr -> 'c
       The type
         "<[[> `A of 'b eval | `B of 'c eval | `C | `D ] as 'a]> expr -> 'a"
       is not compatible with the type
         "<[[> `A of $('_weak2) | `B of $('_weak3) | `C | `D ] as '_weak1]>
         expr -> '_weak1"
       Type "'c eval" is not compatible with type "$('_weak3)"
       The constraints "'c eval = $('weak3)" and "'c eval = 'c eval as 'd"
       have to be compatible.
|}, Principal{|
Uncaught exception: Stack overflow

|}]
let f (x : <[[< `A of $('a) | `B of $('b1) & $('b2) | `C ]]> expr)
    : [< `A of 'a eval | `B of 'b1 eval & 'b2 eval | `C | `D ] = eval x
[%%expect {|
val f : <[[< `A of $('a) | `B of $('b1) & $('b2) | `C ] as 'b]> expr -> 'b =
  <fun>
|}]

(* Quantifiers *)
(* partially re-staged *)
let f (x : <[('a. 'a -> 'a) -> int]> expr)
    : ('a. <[ $('a) -> $('a) ]> eval) -> int = eval x
[%%expect {|
val f :
  <[('a. 'a -> 'a) -> int]> expr -> ('a. <[$('a) -> $('a)]> eval) -> int =
  <fun>
|}]
(* fully re-staged *)
let f (x : <[('a. 'a -> 'a) -> int]> expr)
    : ('a. 'a eval -> 'a eval) -> int = eval x
[%%expect {|
val f : <[('a. 'a -> 'a) -> int]> expr -> ('a. 'a eval -> 'a eval) -> int =
  <fun>
|}]
(* variables from different quantifiers *)
let f (x : <[('a. 'a -> $('b) -> 'a) -> $('b)]> expr)
    : ('a. <[ $('a) -> $('b) -> $('a) ]> eval) -> 'b eval = eval x
[%%expect {|
val f :
  ('c : any) ('d : any) ('b : any) ('e constraint 'e eval = 'd eval).
    <[('a. 'a -> $('c) -> 'a) -> $('d)]> expr ->
    ('a. <[$('a) -> 'b -> $('a)]> eval) -> 'e eval =
  <fun>
|}]
(* nested quantifiers *)
let f (x : <[('a. ('b. 'a -> 'b) -> 'a) -> unit]> expr)
    : ('a. ('b. 'a eval -> 'b eval) -> 'a eval) -> unit = eval x
[%%expect {|
val f :
  <[('a. ('b. 'a -> 'b) -> 'a) -> unit]> expr ->
  ('a. ('b. 'a eval -> 'b eval) -> 'a eval) -> unit = <fun>
|}]
let f (x : <[('a. ('b. ('c. 'a -> 'b -> 'c) -> 'a -> 'b) -> 'a) -> unit]> expr)
    : ('a. ('b. ('c. 'a eval -> 'b eval -> 'c eval) -> 'a eval -> 'b eval)
            -> 'a eval) -> unit = eval x
[%%expect {|
val f :
  <[('a. ('b. ('c. 'a -> 'b -> 'c) -> 'a -> 'b) -> 'a) -> unit]> expr ->
  ('a.
     ('b. ('c. 'a eval -> 'b eval -> 'c eval) -> 'a eval -> 'b eval) ->
     'a eval) ->
  unit = <fun>
|}]

(* Package types *)
let f (x : <[(module Map.OrderedType with type t = $('a)) -> unit]> expr)
    : (module Map.OrderedType with type t = 'a eval) -> unit = eval x
[%%expect {|
val f :
  <[(module Map.OrderedType with type t = $('a)) -> unit]> expr ->
  (module Map.OrderedType with type t = 'a eval) -> unit = <fun>
|}, Principal{|
val f :
  ('a constraint 'a eval = 'a eval as 'b).
    <[(module Map.OrderedType with type t = $('a)) -> unit]> expr ->
    (module Map.OrderedType with type t = 'a eval) -> unit =
  <fun>
|}]

(** Recursion **)
(* CR-soon jbachurski: These types will distribute evals forever and for now
   this is expected behaviour (it tells us that rewrites are proceeding and
   keep yielding unifiable types). However, these should actually just unify
   by memoising eval rewrites (see ticket #6513). *)

let f (x : (<[ <m : $('a) > ]> as 'a) eval) : (< m : 'b > as 'b) = x
[%%expect {|
Uncaught exception: Stack overflow

|}]

let f (x : (<[ <m : $('a) list > ]> as 'a) eval) : (< m : 'b list > as 'b) = x
[%%expect {|
Uncaught exception: Stack overflow

|}]
