(* TEST
 flags = "-extension runtime_metaprogramming";
 expect;
*)

#syntax quotations on

open (struct
  let eval a = Obj.magic a
end : sig
  val eval : 'a expr -> 'a eval
end)
[%%expect{|
val eval : 'a expr -> 'a eval = <fun>
|}]

let must_evals_to_unit e = if true then eval e else ()
[%%expect{|
val must_evals_to_unit : ('a constraint 'a eval = unit). 'a expr -> 'a eval =
  <fun>
|}]

(* why??? *)
let () =
  let f x : <[ _ format6 ]> expr = x in
  must_evals_to_unit
    <[let p = $(f <[""]>) in
      Format.printf p ]>
[%%expect{|
Line 5, characters 6-21:
5 |       Format.printf p ]>
          ^^^^^^^^^^^^^^^
Error: This expression has type "unit" = "unit"
       but an expression was expected of type "'a"
       Type "unit eval" = "unit eval" is not compatible with type "$(unit)"
       The constraint "'a eval = $(unit)" has to be satisfied for "'a = unit".
|}]
