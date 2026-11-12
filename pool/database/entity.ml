open CCFun

module Dynparam = struct
  type t = Pack : 'a Caqti_type.t * 'a -> t

  let empty = Pack (Caqti_type.unit, ())
  let prefix t x (Pack (t', x')) = Pack (Caqti_type.t2 t t', (x, x'))
  let add t x (Pack (t', x')) = Pack (Caqti_type.t2 t' t, (x', x))
end

module Url = struct
  include Pool_model.Base.String

  let field = Pool_message.Field.DatabaseUrl
  let schema () = schema field ()
  let encrypt = Utils.Crypto.String.encrypt_to_string

  let decrypt url =
    let open CCResult in
    url
    |> Utils.Crypto.String.decrypt_from_string
    |> CCResult.map_err (fun _ -> Pool_message.(Error.Decode Field.DatabaseUrl))
    >|= of_string
  ;;

  let to_uri = Uri.of_string
end

module Label = struct
  include Pool_model.Base.String

  let field = Pool_message.Field.DatabaseLabel
  let schema () = schema field ()
  let of_string m = m
  let hash = CCString.hash
  let to_ctx (pool : t) = [ "pool", value pool ]

  let of_ctx_opt : (string * string) list -> t option =
    CCList.assoc_opt ~eq:( = ) "pool" %> CCOption.map of_string
  ;;

  let of_ctx_exn =
    of_ctx_opt
    %> CCOption.get_exn_or
         Pool_message.(Error.Undefined Field.DatabaseLabel |> Error.show)
  ;;
end

module Status = struct
  module Core = struct
    let print = Utils.ppx_printer
    let field = Pool_message.Field.Status

    type t =
      | Active [@name "active"] [@printer print "active"]
      | ConnectionIssue [@name "connection_issue"] [@printer print "connection_issue"]
      | Disabled [@name "disabled"] [@printer print "disabled"]
      | Maintenance [@name "maintenance"] [@printer print "maintenance"]
      | MigrationsConnectionIssue [@name "migrations_connection_issue"]
      [@printer print "migrations_connection_issue"]
      | MigrationsFailed [@name "migrations_failed"] [@printer print "migrations_failed"]
      | MigrationsPending [@name "migrations_pending"]
      [@printer print "migrations_pending"]
    [@@deriving enum, eq, ord, sexp_of, show { with_path = false }, yojson]
  end

  include Pool_model.Base.SelectorType (Core)
  include Core

  let read = Utils.Json.read_variant t_of_yojson

  let of_string str =
    try Ok (read str) with
    | _ -> Error Pool_message.(Error.Invalid Field.Status)
  ;;
end

type t =
  { label : Label.t
  ; url : Url.t [@opaque]
  ; status : Status.t
  }
[@@deriving eq, show, fields]

let create ?(status = Status.Active) label url = { url; label; status }
let root = Label.of_string "root"
let is_root = Label.equal root

type config =
  { url : string
  ; pool_size : int option
  }

let config url pool_size = { url; pool_size }

let schema =
  Conformist.(
    make
      Field.
        [ string
            ~meta:
              "The root database connection url. This is the only string that Sihl needs \
               to connect to a database."
            "DATABASE_URL"
        ; Conformist.optional
            ~meta:
              "The amount of connections in the database connection pool that Sihl \
               manages. If the number is too high, the server might struggle. If the \
               number is too low, your Sihl app performs badly. This can be configured \
               using DATABASE_SIZE and the default is 10."
            (int ~default:10 "DATABASE_SIZE")
        ]
      config)
;;

let database_url () =
  (Sihl.Configuration.read schema).url |> Url.create |> Pool_message.Error.get_or_failwith
;;

let pool_size () =
  (Sihl.Configuration.read schema).pool_size |> CCOption.value ~default:10
;;

(* Functions to run once a transaction has committed, see [after_commit]. *)
module After_commit = struct
  type t = (unit -> unit) list ref

  let create () : t = ref []
  let add (t : t) f = t := f :: !t

  (* In registration order. A failing hook is reported to [on_error] and doesn't
     stop the others: the transaction has already committed. *)
  let run ~on_error (t : t) =
    CCList.rev !t
    |> CCList.iter (fun hook ->
      try hook () with
      | exn -> on_error exn)
  ;;
end

type no_transaction = [ `no_transaction ]
type transaction = [ `transaction ]

type !_ ctx =
  | Label :
      { label : Label.t
      ; tags : Logs.Tag.set
      }
      -> no_transaction ctx
  | Connection :
      { connection : Caqti_lwt.connection
      ; label : Label.t
      ; tags : Logs.Tag.set
      ; mutex : Lwt_mutex.t
      }
      -> no_transaction ctx
  | TransactionalConnection :
      { connection : Caqti_lwt.connection
      ; label : Label.t
      ; tags : Logs.Tag.set
      ; mutex : Lwt_mutex.t
      ; on_commit : After_commit.t
      }
      -> transaction ctx

type any_ctx = Any : 'maybe_txn ctx -> any_ctx [@@ocaml.unboxed]

type _ txn =
  | Yes : transaction txn
  | No : no_transaction txn

let label_of_ctx (type maybe_transaction) : maybe_transaction ctx -> Label.t = function
  | Label { label; _ } | Connection { label; _ } | TransactionalConnection { label; _ } ->
    label
;;

let to_ctx db_ctx = Label.to_ctx (label_of_ctx db_ctx)

let txn_of_ctx (type maybe_transaction) : maybe_transaction ctx -> maybe_transaction txn
  = function
  | Label _ -> No
  | Connection _ -> No
  | TransactionalConnection _ -> Yes
;;

let is_transaction (type maybe_transaction) (ctx : maybe_transaction ctx) =
  match txn_of_ctx ctx with
  | Yes -> true
  | No -> false
;;

let after_commit (type maybe_transaction) (ctx : maybe_transaction ctx) f =
  match ctx with
  | TransactionalConnection { on_commit; _ } -> After_commit.add on_commit f
  | Label _ | Connection _ -> f ()
;;
