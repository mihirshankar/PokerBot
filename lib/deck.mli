type t

(* Create a full deck *)
val create : unit -> t

(* Shuffle  deck *)
val shuffle : t -> t

(* Draw a specific number of cards *)
val draw : t -> int -> Card.t list * t

(* Get remaining card count *)
val card_count : t -> int

(* Check if deck is empty *)
val is_empty : t -> bool
