open CCFun.Infix

module Tags = struct
  let label = Veins.Ctx.label_tag
  let add = Entity.to_veins_label %> Logs.Tag.add label
  let create database = Logs.Tag.empty |> add database
  let extend label = CCOption.map_or ~default:(create label) (add label)
  let of_db_ctx = Veins.Ctx.tags

  let merge ctx tags =
    Logs.Tag.fold
      (fun (Logs.Tag.V (k, v)) acc -> Logs.Tag.add k v acc)
      (of_db_ctx ctx)
      tags
  ;;
end
