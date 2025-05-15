val drop : int -> 'a list -> 'a list
(** [drop n lst] removes the first [n] elements from [lst], returning the
    remaining list or [] if [n] exceeds the list length. *)

val ranks : Card.rank list
(** [ranks] is the list of card ranks from Ace down to Two. *)

val bucket_list : ((Card.card * Card.card) * string) array
(** [bucket_list] is a 169-element array of all hole-card buckets, each as a
    pair ((card*card), string) representing a bucket. *)

val rep_hole_of_index : int -> Card.card * Card.card
(** [rep_hole_of_index i] returns the hole-card pair at index [i] in
    [bucket_list]. Raises [Invalid_argument] if [i] is out of range. *)

val hand_bucket_of_index : int -> string
(** [hand_bucket_of_index i] returns the bucket name at index [i] in
    [bucket_list]. Raises [Invalid_argument] if [i] is out of range. *)
