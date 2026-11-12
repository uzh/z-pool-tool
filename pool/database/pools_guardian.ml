(* Guardian runs on pool's own database layer: same connection pools, and the
   caller's held connection or open transaction. Guardian derives the rest of
   its database functions from these. *)
module Make (Db : Pools_sig.Sig) = Guardian_backend.Database.Make (struct
    type 'a ctx = 'a Entity.ctx
    type default = Entity.no_transaction

    (* Pool always passes the context explicitly. *)
    let default_ctx () =
      raise Pool_message.(Error.Exn (Error.Undefined Field.DatabaseLabel))
    ;;

    let label db_ctx = Entity.(label_of_ctx db_ctx |> Label.value)
    let is_transaction = Entity.is_transaction
    let after_commit = Entity.after_commit

    (* Pool only runs on single-URL databases (every capability) until it
       moves to veins; the declared capabilities aren't checked here. *)
    let query ~needs:(_ : Veins.Capability.t list) = Db.query

    let transaction_iter ~needs:(_ : Veins.Capability.t list) db_ctx fns =
      Db.transaction_iter db_ctx fns
    ;;
  end)
