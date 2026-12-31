(** The failure every database call raises (veins' {!Veins.Error.Failed}),
    carrying the label, login and role it happened on and the untouched caqti
    error.
    Match on {!cause} — mapping [`Unique_violation] onto an "already exists"
    message, for instance — instead of on rendered error strings. *)

type failure = Veins.Error.failure =
  { label : Veins.Label.t
  ; login : Veins.Login.t
  ; role : string option
  ; error : Caqti_error.t
  }

exception Failed of failure

val create : Entity.Label.t -> Caqti_error.t -> failure

(** caqti's classification of a statement the server rejected. [None] for the
    errors that carry no cause: connecting, encoding, decoding. *)
val cause : Caqti_error.t -> Caqti_error.cause option

(** {!cause} for an exception, covering both {!Failed} and [Caqti_error.Exn]. *)
val cause_of_exn : exn -> Caqti_error.cause option
