module Equilibrium : sig
  val num_hands : int
  (** Number of distinct hole-card buckets. *)

  val compute_equity_matrix : unit -> float array array
  (** [compute_equity_matrix ()] builds the Monte Carlo equity matrix over all
      hole-card bucket combinations, returning an n x n float array where each
      entry is the equity of bucket i versus bucket j. *)

  val save_eq_to_json : string -> float array array -> unit
  (** [save_eq_to_json f mat] converts the equity matrix [mat] to a JSON format
      and writes it to [f]. *)

  val load_eq_from_json : string -> float array array
  (** [load_eq_from_json f] reads a JSON-formatted equity matrix from [f] and
      returns it as a float array array. *)

  val compute_ranges :
    float -> float -> float -> float array array -> float array * float array
  (** [compute_ranges sb_thresh bb_thresh k equity] returns the SB shove and BB
      call frequency arrays based on the computed equity matrix [equity], the
      [sb_thresh] and [bb_thresh] thresholds, and the constant [k]. *)

  val solve : float -> float -> float array array * float array array
  (** [solve sb_thresh bb_thresh] generates closed-form SB push and BB call
      ranges using the precomputed equity matrix by applying a logistic mix
      around [sb_thresh] and a threshold at [bb_thresh], returning a tuple of
      strategy arrays. *)
end
