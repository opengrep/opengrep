let slash : char list = [ '/' ]

let segments ~(separators : char list) (str : string) : string list =
  List.fold_left
    (fun (segments : string list) (separator : char) ->
      List.concat_map (String.split_on_char separator) segments)
    [ str ] separators

let path_segments ~(separators : char list) (str : string) : string list =
  List.filter
    (fun (segment : string) ->
      not (String.equal segment "" || String.equal segment "."))
    (segments ~separators str)

let normalised_segments ~(separators : char list) (str : string) : string list =
  List.fold_left
    (fun (reversed : string list) (segment : string) ->
      match (segment, reversed) with
      | ("" | "."), _ -> reversed
      | "..", (previous : string) :: (rest : string list)
        when not (String.equal previous "..") ->
          rest
      | _ -> segment :: reversed)
    []
    (segments ~separators str)
  |> List.rev

let last_segment ~(separators : char list) (str : string) : string =
  List_.last_opt (path_segments ~separators str) |> Option.value ~default:str

let without_extension ~(extensions : string list) (str : string) : string =
  match
    List.find_opt
      (fun (extension : string) ->
        String.length str > String.length extension
        && String.ends_with ~suffix:extension str)
      extensions
  with
  | Some (extension : string) ->
      String.sub str 0 (String.length str - String.length extension)
  | None -> str

let is_scheme_char (c : char) : bool =
  Char.Ascii.is_alphanum c || Char.equal c '+' || Char.equal c '-'
  || Char.equal c '.'

let scheme_and_reference (str : string) : (string * string) option =
  match String.index_opt str ':' with
  | Some (colon : int) when colon > 0 && Char.Ascii.is_letter str.[0] ->
      let scheme = String.sub str 0 colon in
      if String.for_all is_scheme_char scheme then
        Some
          ( String.lowercase_ascii scheme,
            String.sub str (colon + 1) (String.length str - colon - 1) )
      else None
  | Some _
  | None ->
      None

let is_windows_drive (segment : string) : bool =
  Int.equal (String.length segment) 2
  && Char.Ascii.is_letter segment.[0]
  && Char.equal segment.[1] ':'
