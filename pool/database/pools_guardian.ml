(* Guardian runs on pool's database layer: the same veins pools, and the
   caller's held connection or open transaction. Guardian derives the rest of
   its database functions from these. *)
module Make (Db : Veins.Pools_sig.Sig) = Guardian_backend.Database.Make (struct
    type ('a, 'g) ctx = ('a, 'g) Veins.Ctx.t
    type default = Veins.Ctx.no_transaction

    (* Pool always passes the context explicitly. *)
    let default_ctx () =
      raise Pool_message.(Error.Exn (Error.Undefined Field.DatabaseLabel))
    ;;

    let label db_ctx = Veins.Ctx.label db_ctx |> Veins.Label.value
    let is_transaction = Veins.Ctx.is_transaction
    let after_commit = Veins.Ctx.after_commit
    let query = Db.query
    let transaction_iter = Db.transaction_iter
  end)
