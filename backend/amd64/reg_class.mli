[@@@ocaml.warning "+a-40-41-42"]

type _ reg_class =
  | GPR : [`GPR] reg_class
    (* 64-bit integer registers. The same name is used regardless of the width
       of the value stored in the register. *)
  | SIMD : [`SIMD] reg_class
(* 128/256/512-bit SIMD registers. Different names are used when storing
   different sized values. *)

type t = P : _ reg_class -> t [@@unboxed]

include Reg_class_utils.T with type t := t

module Tbl : Reg_class_utils.Tbl with type reg_class = t

module Save_simd_regs : sig
  type t =
    | Save_none
    | Save_xmm
    | Save_ymm
    | Save_zmm

  val all : t list

  val extension_name : t -> string option

  val symbol_suffix : t -> string
end

val gc_regs_offset :
  simd:Save_simd_regs.t -> Cmm.machtype_component -> Phys_reg.t -> int
