#syntax quotations on

open (struct
  let eval a = Obj.magic a
end : sig
  val eval : 'a expr -> 'a eval
end)

module M : sig
  val f : unit
end = struct
  let f x y = function true -> x | false -> eval (eval y)
end
