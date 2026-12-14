open Imports

module Multipart = struct
  type part =
    { name : string
    ; filename : string option
    ; content_type : string
    ; body : string option Eio.Stream.t
    }

  type t = (string * part) list

  let content_type h = Multipart_form.Header.content_type h
  let content_disposition h = Multipart_form.Header.content_disposition h

  let name_of_header h =
    content_disposition h
    |> Fun.flip Option.bind Multipart_form.Content_disposition.name

  let stream ~sw ?(bounds = 10) ~identify reader content_type =
    let output = Eio.Stream.create max_int in
    let q = Queue.create () in
    let fresh_id =
      let r = ref 0 in
      fun () ->
        incr r;
        !r
    in
    let emitters header =
      let id = fresh_id () in
      Queue.push (`Id (header, id)) q;
      let push = function
        | None -> Queue.push (`End_of_part id) q
        | Some data -> Queue.push (`Data (id, data)) q
      in
      push, id
    in
    let parser = Multipart_form.parse ~emitters content_type in
    let tbl = Hashtbl.create 0x10 in
    let rec go () =
      match Queue.pop q with
      | `Id (header, id) ->
        let client_id = identify header in
        let stream = Eio.Stream.create bounds in
        Hashtbl.add tbl id (client_id, stream);
        Eio.Stream.add output (Some (client_id, header, stream));
        go ()
      | `Data (id, data) ->
        let _, stream = Hashtbl.find tbl id in
        Eio.Stream.add stream (Some data);
        go ()
      | `End_of_part id ->
        let _, stream = Hashtbl.find tbl id in
        Eio.Stream.add stream None;
        go ()
      | exception Queue.Empty ->
        let data =
          let slice = Bytesrw.Bytes.Reader.read reader in
          if Bytesrw.Bytes.Slice.is_eod slice
          then `Eof
          else `String (Bytesrw.Bytes.Slice.to_string slice)
        in
        (match parser data with
        | `Continue -> go ()
        | `Done t ->
          let client_id_of_id id =
            let client_id, _ = Hashtbl.find tbl id in
            client_id
          in
          Eio.Stream.add output None;
          Result.Ok (Multipart_form.map client_id_of_id t)
        | `Fail _ ->
          Eio.Stream.add output None;
          Result.Error (`Msg "Invalid multipart/form"))
    in
    Eio.Fiber.fork_promise ~sw go, output

  let ( <.> ) f g x = f (g x)
  let add_new_line s = s ^ "\r\n"

  let request_ctype request =
    let default =
      Multipart_form.(
        Content_type.make
          `Text
          (`Iana_token "plain")
          Content_type.Parameters.empty)
    in
    Request.header "content-type" request
    |> Fun.flip
         Option.bind
         (Result.to_option
         <.> (Multipart_form.Content_type.of_string <.> add_new_line))
    |> Option.value ~default

  let body_to_string body =
    let buffer = Buffer.create 1024 in
    let rec go () =
      match Eio.Stream.take body with
      | Some chunk ->
        Buffer.add_string buffer chunk;
        go ()
      | None -> Buffer.contents buffer
    in
    go ()

  let preload s =
    let st = Eio.Stream.create 2 in
    if s <> "" then Eio.Stream.add st (Some s);
    Eio.Stream.add st None;
    st

  let drain_body body =
    let rec go () =
      match Eio.Stream.take body with Some _ -> go () | None -> ()
    in
    go ()

  type cursor =
    { output :
        (string option * Multipart_form.Header.t * string option Eio.Stream.t)
          option
          Eio.Stream.t
    ; promise :
        ( (string option Multipart_form.t, [ `Msg of string ]) result
          , exn )
          result
          Eio.Promise.t
    }

  let make_cursor ~sw request =
    let ctype = request_ctype request in
    let promise, output =
      stream ~sw ~identify:name_of_header (Request.body request) ctype
    in
    { output; promise }

  let next_part cursor =
    match Eio.Stream.take cursor.output with
    | None -> None
    | Some (name, header, bounded_body) ->
      (* Eagerly drain the bounded body stream into a Buffer. This unblocks the
         parser fiber immediately (no backpressure accumulation) and avoids the
         need to track whether the caller consumed the stream, which would cause
         drain_body to block on an empty stream. *)
      let content = body_to_string bounded_body in
      let key = Option.value name ~default:"" in
      Some
        { name = key
        ; filename =
            content_disposition header
            |> Fun.flip Option.bind Multipart_form.Content_disposition.filename
        ; content_type =
            content_type header |> Multipart_form.Content_type.to_string
        ; body = preload content
        }

  let parse request =
    Eio.Switch.run @@ fun sw ->
    let cursor = make_cursor ~sw request in
    let rec go acc =
      match next_part cursor with
      | None ->
        (* Output stream exhausted; check the promise to distinguish a
           successful parse from a malformed body. *)
        (match Eio.Promise.await_exn cursor.promise with
        | Ok _ -> Ok (List.rev acc)
        | Error e -> Error e)
      | Some part -> go ((part.name, part) :: acc)
    in
    go []

  let part_to_string part = body_to_string part.body
  let get_part key fields = List.assoc_opt key fields

  let get_all_parts key fields =
    List.filter_map
      (fun (k, part) -> if String.equal k key then Some part else None)
      fields

  let get_field key fields =
    Option.map (fun { body; _ } -> body_to_string body) (get_part key fields)

  let get_all_fields key fields =
    let parts = get_all_parts key fields in
    let rec read_all acc = function
      | [] -> List.rev acc
      | { body; _ } :: rest -> read_all (body_to_string body :: acc) rest
    in
    read_all [] parts

  type node =
    | Object of (string, node) Hashtbl.t
    | Array of node list
    | Part of part

  let drain_part part = drain_body part.body

  let rec drain_node = function
    | Part part -> drain_part part
    | Array nodes -> List.iter drain_node nodes
    | Object tbl -> Hashtbl.iter (fun _ node -> drain_node node) tbl

  let to_tree (parts : t) : node =
    (* Group parts by name; multiple parts with the same name form an array. Per
       OpenAPI multipart spec, nested objects/arrays are encoded as a single
       part with Content-Type: application/json rather than bracket notation. *)
    let by_name = Hashtbl.create 16 in
    List.iter
      (fun (name, part) ->
         match Hashtbl.find_opt by_name name with
         | None -> Hashtbl.add by_name name [ part ]
         | Some existing -> Hashtbl.replace by_name name (part :: existing))
      parts;
    let root_tbl = Hashtbl.create (Hashtbl.length by_name) in
    Hashtbl.iter
      (fun name part_list ->
         let ordered = List.rev part_list in
         let node =
           match ordered with
           | [ single ] -> Part single
           | multiple -> Array (List.map (fun p -> Part p) multiple)
         in
         Hashtbl.add root_tbl name node)
      by_name;
    Object root_tbl

  module Cursor = struct
    type t = cursor

    let make = make_cursor
    let next = next_part
  end
end

module Urlencoded = struct
  type t = (string * string list) list

  let of_string s = if s = "" then [] else s |> Uri.query_of_encoded
  let of_body body = Bytesrw.Bytes.Reader.to_string body |> of_string

  let of_query request =
    let target = Request.target request in
    match String.index_opt target '?' with
    | Some i ->
      of_string
        (String.sub target ~pos:(i + 1) ~len:(String.length target - i - 1))
    | None -> []

  (* Merge duplicate keys into one entry each, in first-seen order, with the
     values in order. A form body can repeat a key many thousands of times, so
     past a handful of pairs this uses a table: scanning a list per pair, as
     small forms do, would be quadratic. Both give the same result. *)
  let small_form = 16

  let group_small params =
    let rec add key values = function
      | [] -> [ key, values ]
      | (k, existing) :: rest when String.equal k key ->
        (k, existing @ values) :: rest
      | param :: rest -> param :: add key values rest
    in
    List.fold_left (fun acc (k, vs) -> add k vs acc) [] params

  let group_large params =
    let index = Hashtbl.create 64 in
    let groups = Dynarray.create () in
    List.iter
      (fun (key, values) ->
         match Hashtbl.find_opt index key with
         | Some i ->
           let k, rev = Dynarray.get groups i in
           Dynarray.set groups i (k, List.rev_append values rev)
         | None ->
           Hashtbl.add index key (Dynarray.length groups);
           Dynarray.add_last groups (key, List.rev values))
      params;
    Dynarray.fold_right (fun (k, rev) acc -> (k, List.rev rev) :: acc) groups []

  let group params =
    if List.compare_length_with params small_form <= 0
    then group_small params
    else group_large params

  (* Normalize by grouping duplicate keys into a single entry with all values *)
  let normalize params =
    group params |> List.sort (fun (k1, _) (k2, _) -> String.compare k1 k2)

  (* Get the first value for a key, returns None if key doesn't exist *)
  let get key params =
    match List.assoc_opt key params with
    | None -> None
    | Some [] -> None
    | Some (v :: _) -> Some v

  (* Get all values for a key as a list *)
  let get_list key params =
    List.filter_map
      (fun (k, vs) -> if String.equal k key then Some vs else None)
      params
    |> List.concat

  type node =
    | Object of (string, node) Hashtbl.t
    | Array of node Dynarray.t
    | Value of string list
    | Hole (* an array slot skipped by a sparse index; a later index fills it *)

  let has_nested_key params =
    List.exists (fun (key, _) -> String.contains key '[') params

  let flat_to_json params =
    let field (key, values) =
      ( Jsont.Json.name key
      , match values with
        | [] -> Jsont.Json.null ()
        | [ v ] -> Jsont.Json.string v
        | vs -> Jsont.Json.list (List.map Jsont.Json.string vs) )
    in
    Jsont.Json.object' (List.map field (group params))

  (* An array index is decimal digits only, at most 9 of them so it cannot
     overflow. [int_of_string] would also accept "-1", "0x10" and "1_0". *)
  let parse_index s =
    let n = String.length s in
    let rec go i acc =
      if i = n
      then Some acc
      else
        match String.unsafe_get s i with
        | '0' .. '9' as c -> go (i + 1) ((acc * 10) + Char.code c - 48)
        | _ -> None
    in
    if n = 0 || n > 9 then None else go 0 0

  (* How many slots an index may skip past the end of an array, on top of one
     per distinct key in the form; the skipped slots become [null]. Without a
     bound, [a[99999999]=1] makes a ten-byte request build a hundred million
     slots. Scaling with the key count keeps arrays linear in the request while
     still accepting indices in any order: a form can only fill as many slots as
     it has keys, so [a[24]..a[0]] sent in reverse is kept whole. *)
  let max_index_gap = 20

  (* Pairs are inserted in request order, so [items[2]] fills the slot that
     [items[10]] padded instead of being sorted after it. *)
  let nested_to_json params =
    let params = group params in
    let max_gap = max_index_gap + List.length params in
    let parse_key key =
      match String.split_on_char ~sep:'[' key with
      | [] -> []
      | base :: rest ->
        let sanitize_part part =
          if String.ends_with ~suffix:"]" part
          then String.sub part ~pos:0 ~len:(String.length part - 1)
          else part (* This would be a malformed key like `user[name` *)
        in
        base :: List.map sanitize_part rest
    in
    (* The container for the path after a key: [items[]] and [items[0]] are
       arrays, anything else an object. *)
    let container_for = function
      | "" :: _ -> Array (Dynarray.create ())
      | x :: _ when Option.is_some (parse_index x) -> Array (Dynarray.create ())
      | _ -> Object (Hashtbl.create 4)
    in
    let root = Object (Hashtbl.create 16) in
    (* An element created at an index only becomes an array for [[]]:
       [b[0][0]=1] gives [[{"0": "1"}]], as it always has. *)
    let element_for values = function
      | [] -> Value values
      | "" :: _ -> Array (Dynarray.create ())
      | _ -> Object (Hashtbl.create 4)
    in
    (* Conflicting paths, such as [user[name]] after [user], invalid indices
       such as [a[x]] or [a[-1]] after [a[0]], and indices more than [max_gap]
       past the end of an array are ignored. *)
    let rec insert node path values =
      match node, path with
      | _, [] -> ()
      | Object h, [ key ] ->
        (* If a value for the same key already exists, this will overwrite. This
           is standard behavior; the last value sent wins. *)
        Hashtbl.replace h key (Value values)
      | Object h, key :: rest ->
        let next_node =
          match Hashtbl.find_opt h key with
          | Some n -> n
          | None ->
            let new_node = container_for rest in
            Hashtbl.add h key new_node;
            new_node
        in
        insert next_node rest values
      | Array l, "" :: rest ->
        (match rest with
        | [] ->
          (* Simple array of values: tags[]=foo&tags[]=bar Add each value as a
             separate element to the array. *)
          List.iter (fun v -> Dynarray.add_last l (Value [ v ])) values
        | _ ->
          (* Array of objects: items[][id]=1&items[][name]=foo Create a new
             object and recurse into it. *)
          let new_obj = Object (Hashtbl.create 4) in
          Dynarray.add_last l new_obj;
          insert new_obj rest values)
      | Array l, key :: rest ->
        (* items[0][id]: the array is indexed like an object with integer
           keys. *)
        (match parse_index key with
        | None -> ()
        | Some idx ->
          let len = Dynarray.length l in
          if idx < len
          then
            match Dynarray.get l idx with
            | Hole ->
              let new_node = element_for values rest in
              Dynarray.set l idx new_node;
              insert new_node rest values
            | existing -> insert existing rest values
          else if idx - len <= max_gap
          then begin
            for _ = len to idx - 1 do
              Dynarray.add_last l Hole
            done;
            let new_node = element_for values rest in
            Dynarray.add_last l new_node;
            insert new_node rest values
          end)
      | (Value _ | Hole), _ :: _ ->
        (* e.g., trying to insert into `user[name]` when `user` is already a
           value. *)
        ()
    in
    List.iter (fun (key, values) -> insert root (parse_key key) values) params;
    let rec as_json = function
      | Object h ->
        Jsont.Json.object'
          (Hashtbl.to_seq h
          |> List.of_seq
          |> List.map (fun (k, v) -> Jsont.Json.name k, as_json v))
      | Array l -> Jsont.Json.list (Dynarray.to_list (Dynarray.map as_json l))
      | Value [] | Hole -> Jsont.Json.null ()
      | Value [ v ] -> Jsont.Json.string v
      | Value vs -> Jsont.Json.list (List.map Jsont.Json.string vs)
    in
    as_json root

  let to_json params =
    if has_nested_key params then nested_to_json params else flat_to_json params
end
