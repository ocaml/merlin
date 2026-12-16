(** An all-or-nothing cache mechanism that can be used for any phase *)

module type S = sig
  (** Phase input *)
  type input

  (** Phase output *)
  type output

  (** Phase computation *)
  val f : input -> output

  (** Phase title for logging *)
  val title : string

  module Fingerprint : sig
    (** Fingerprint used to determine whether the cache should be invalidated *)
    type t

    (** Creates a fingerprint from the phase input *)
    val make : input -> (t, string) result

    (** Determines whether two fingerprints are the same *)
    val equal : t -> t -> bool
  end
end

module With_cache (Phase : S) : sig
  type t = { output : Phase.output; cache_was_hit : bool }

  (** [apply ~cache_disabling ~force_invalidation ~update_cache phase_input]
      runs the phase computation [Phase.f phase_input], if there's some
      [cache_disabling]. Otherwise, the phase computation is run with a cache
      mechanism. Whether the cache is invalidated depends on the outcome of a
      [Phase.Fingerprint] comparison between the current fingerprint and the
      last one. Additionally, the invalidation of the cache can be forced by
      setting the [force_invalidation] parameter to [true]. When [update_cache]
      is [false] (defaults to [true]), a cache miss computes the output without
      updating or invalidating the existing cached entry. *)
  val apply :
    ?cache_disabling:string option ->
    ?force_invalidation:bool ->
    ?update_cache:bool ->
    Phase.input ->
    t
end
