[@@@ocaml.warning "+a-40-41-42"]

(* Definition of register classes for a given backend. *)
module type T = sig
  (** The "enum" representing the different classes. *)
  type t [@@immediate]

  module Phys_reg : sig
    type t [@@immediate]

    include Identifiable.S with type t := t

    val to_int : t -> int

    val of_int : int -> t
  end

  (** The list of all classes. *)
  val all : t list

  val reg_index_in_class : t -> Phys_reg.t -> int

  val phys_reg : t -> reg_index_in_class:int -> Phys_reg.t

  val num_available_registers : t -> int

  val num_registers : t -> int

  val register_name : Cmm.machtype_component -> Phys_reg.t -> string

  val equal : t -> t -> bool

  val hash : t -> int

  val print : Format.formatter -> t -> unit

  val of_machtype : Cmm.machtype_component -> t

  val dwarf_reg_number : Cmm.machtype_component -> Phys_reg.t -> int option
end

(** Definition of tables with register classes as keys. All register classes are
    always bound. *)
module type Tbl = sig
  type reg_class

  type 'a t

  (** Creates a table by calling [f] on each and every register class to get the
      initial value for that class. *)
  val init : f:(reg_class -> 'a) -> 'a t

  val map : 'a t -> f:('a -> 'b) -> 'b t

  val iter : 'a t -> f:(reg_class -> 'a -> unit) -> unit

  val find : 'a t -> reg_class -> 'a
end

module Make_tbl (RC : T) : Tbl with type reg_class = RC.t
