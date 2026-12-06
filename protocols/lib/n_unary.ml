type t = BitNot | Negate

(* [~] complements the 32-bit two's-complement value, as constant folding
   ([Exp.n_bit_not]) and the bit-vector encoding do; it is not negation. *)
let eval : t -> int -> int = function
  | BitNot -> fun x -> Int32.(of_int x |> lognot |> to_int)
  | Negate -> fun x -> -x

let to_string : t -> string = function BitNot -> "~" | Negate -> "-"
