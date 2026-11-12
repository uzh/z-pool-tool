(* veins raises these; see Veins.Error. *)

type failure = Veins.Error.failure =
  { label : Veins.Label.t
  ; role : Veins.Role.t option
  ; error : Caqti_error.t
  }

exception Failed = Veins.Error.Failed

let create label error = Veins.Error.failure (Entity.to_veins_label label) error
let cause = Veins.Error.cause
let cause_of_exn = Veins.Error.cause_of_exn
