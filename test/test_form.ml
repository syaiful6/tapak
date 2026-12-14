open Tapak

let urlencoded_testable =
  Alcotest.testable
    (fun ppf lst ->
       Format.fprintf ppf "[";
       List.iter
         (fun (k, vs) ->
            Format.fprintf ppf "%s: [%s]; " k (String.concat ", " vs))
         lst;
       Format.fprintf ppf "]")
    (fun a b ->
       (* Simple structural equality for lists with duplicate keys *)
       List.length a = List.length b
       && List.for_all2
            (fun (k1, vs1) (k2, vs2) ->
               String.equal k1 k2
               && List.length vs1 = List.length vs2
               && List.for_all2 String.equal vs1 vs2)
            a
            b)

let test_of_string_empty () =
  let result = Form.Urlencoded.of_string "" in
  Alcotest.(check urlencoded_testable)
    "Empty string returns empty list"
    []
    result

let test_of_string_single_param () =
  let result = Form.Urlencoded.of_string "name=value" in
  Alcotest.(check urlencoded_testable)
    "Single parameter"
    [ "name", [ "value" ] ]
    result

let test_of_string_multiple_params () =
  let result = Form.Urlencoded.of_string "name=value&foo=bar" in
  Alcotest.(check urlencoded_testable)
    "Multiple parameters"
    [ "name", [ "value" ]; "foo", [ "bar" ] ]
    result

let test_of_string_multiple_values () =
  let result = Form.Urlencoded.of_string "color=red&color=blue&color=green" in
  (* Uri.query_of_encoded returns duplicate keys as separate entries, not
     merged *)
  Alcotest.(check urlencoded_testable)
    "Multiple values for same key"
    [ "color", [ "red" ]; "color", [ "blue" ]; "color", [ "green" ] ]
    result

let test_of_string_url_encoded_chars () =
  let result =
    Form.Urlencoded.of_string "message=hello%20world&special=%21%40%23"
  in
  Alcotest.(check urlencoded_testable)
    "URL-encoded special characters"
    [ "message", [ "hello world" ]; "special", [ "!@#" ] ]
    result

let test_of_string_empty_value () =
  let result = Form.Urlencoded.of_string "key=&other=value" in
  Alcotest.(check urlencoded_testable)
    "Empty value"
    [ "key", [ "" ]; "other", [ "value" ] ]
    result

let test_of_string_no_value () =
  let result = Form.Urlencoded.of_string "flag&other=value" in
  (* Uri.query_of_encoded treats keys without values as having an empty list *)
  Alcotest.(check urlencoded_testable)
    "Key without value"
    [ "flag", []; "other", [ "value" ] ]
    result

let test_of_string_plus_as_space () =
  let result = Form.Urlencoded.of_string "name=hello+world" in
  Alcotest.(check urlencoded_testable)
    "Plus sign decoded as space"
    [ "name", [ "hello world" ] ]
    result

let test_of_string_complex () =
  let result =
    Form.Urlencoded.of_string
      "user=john&email=john%40example.com&tags=ocaml&tags=web&active="
  in
  Alcotest.(check urlencoded_testable)
    "Complex form with mixed types"
    [ "user", [ "john" ]
    ; "email", [ "john@example.com" ]
    ; "tags", [ "ocaml" ]
    ; "tags", [ "web" ]
    ; "active", [ "" ]
    ]
    result

let test_of_body_success () =
  let body_content = "name=value&foo=bar" in
  let body = Bytesrw.Bytes.Reader.of_string body_content in
  let result = Form.Urlencoded.of_body body in
  Alcotest.(check urlencoded_testable)
    "Parse body successfully"
    [ "name", [ "value" ]; "foo", [ "bar" ] ]
    result

let test_of_body_empty () =
  let body = Bytesrw.Bytes.Reader.empty () in
  let result = Form.Urlencoded.of_body body in
  Alcotest.(check urlencoded_testable) "Parse empty body" [] result

let make_test_request_with_query query =
  let target = "/test" ^ query in
  Request.make ~body:(Bytesrw.Bytes.Reader.empty ()) target

let test_of_query_empty () =
  let request = make_test_request_with_query "" in
  let result = Form.Urlencoded.of_query request in
  Alcotest.(check urlencoded_testable) "No query string" [] result

let test_of_query_single_param () =
  let request = make_test_request_with_query "?name=value" in
  let result = Form.Urlencoded.of_query request in
  Alcotest.(check urlencoded_testable)
    "Single query parameter"
    [ "name", [ "value" ] ]
    result

let test_of_query_multiple_params () =
  let request = make_test_request_with_query "?name=value&foo=bar&baz=qux" in
  let result = Form.Urlencoded.of_query request in
  Alcotest.(check urlencoded_testable)
    "Multiple query parameters"
    [ "name", [ "value" ]; "foo", [ "bar" ]; "baz", [ "qux" ] ]
    result

let test_of_query_multiple_values () =
  let request =
    make_test_request_with_query "?tag=ocaml&tag=web&tag=framework"
  in
  let result = Form.Urlencoded.of_query request in
  Alcotest.(check urlencoded_testable)
    "Multiple values for same parameter"
    [ "tag", [ "ocaml" ]; "tag", [ "web" ]; "tag", [ "framework" ] ]
    result

let test_of_query_encoded_chars () =
  let request =
    make_test_request_with_query
      "?message=hello%20world&email=test%40example.com"
  in
  let result = Form.Urlencoded.of_query request in
  Alcotest.(check urlencoded_testable)
    "URL-encoded characters in query"
    [ "message", [ "hello world" ]; "email", [ "test@example.com" ] ]
    result

let test_normalize_empty () =
  let result = Form.Urlencoded.normalize [] in
  Alcotest.(check urlencoded_testable) "Normalize empty list" [] result

let test_normalize_single_key () =
  let params = [ "name", [ "value" ]; "foo", [ "bar" ] ] in
  let result = Form.Urlencoded.normalize params in
  Alcotest.(check urlencoded_testable)
    "Normalize with no duplicates"
    [ "foo", [ "bar" ]; "name", [ "value" ] ]
    result

let test_normalize_duplicate_keys () =
  let params =
    [ "color", [ "red" ]
    ; "name", [ "John" ]
    ; "color", [ "blue" ]
    ; "color", [ "green" ]
    ]
  in
  let result = Form.Urlencoded.normalize params in
  Alcotest.(check urlencoded_testable)
    "Normalize duplicate keys"
    [ "color", [ "red"; "blue"; "green" ]; "name", [ "John" ] ]
    result

let test_normalize_preserves_order_within_key () =
  let params =
    [ "tag", [ "first" ]; "tag", [ "second" ]; "tag", [ "third" ] ]
  in
  let result = Form.Urlencoded.normalize params in
  Alcotest.(check urlencoded_testable)
    "Normalize preserves order of values"
    [ "tag", [ "first"; "second"; "third" ] ]
    result

let test_get_existing_key () =
  let params = [ "name", [ "John" ]; "age", [ "30" ] ] in
  let result = Form.Urlencoded.get "name" params in
  Alcotest.(check (option string)) "Get existing key" (Some "John") result

let test_get_missing_key () =
  let params = [ "name", [ "John" ] ] in
  let result = Form.Urlencoded.get "age" params in
  Alcotest.(check (option string)) "Get missing key" None result

let test_get_empty_value () =
  let params = [ "flag", [] ] in
  let result = Form.Urlencoded.get "flag" params in
  Alcotest.(check (option string)) "Get key with empty value list" None result

let test_get_first_of_multiple () =
  let params = [ "color", [ "red" ]; "color", [ "blue" ] ] in
  let result = Form.Urlencoded.get "color" params in
  Alcotest.(check (option string))
    "Get first value when multiple exist"
    (Some "red")
    result

let test_get_list_single_value () =
  let params = [ "name", [ "John" ]; "age", [ "30" ] ] in
  let result = Form.Urlencoded.get_list "name" params in
  Alcotest.(check (list string)) "Get list with single value" [ "John" ] result

let test_get_list_multiple_values () =
  let params =
    [ "color", [ "red" ]
    ; "name", [ "John" ]
    ; "color", [ "blue" ]
    ; "color", [ "green" ]
    ]
  in
  let result = Form.Urlencoded.get_list "color" params in
  Alcotest.(check (list string))
    "Get list with multiple values across entries"
    [ "red"; "blue"; "green" ]
    result

let test_get_list_missing_key () =
  let params = [ "name", [ "John" ] ] in
  let result = Form.Urlencoded.get_list "age" params in
  Alcotest.(check (list string)) "Get list for missing key" [] result

let test_get_list_normalized () =
  let params =
    [ "color", [ "red" ]; "color", [ "blue" ] ] |> Form.Urlencoded.normalize
  in
  let result = Form.Urlencoded.get_list "color" params in
  Alcotest.(check (list string))
    "Get list from normalized params"
    [ "red"; "blue" ]
    result

let test_django_style_workflow () =
  (* Simulate receiving ?color=red&color=blue&name=John&tags=ocaml&tags=web *)
  let raw_params =
    Form.Urlencoded.of_string
      "color=red&color=blue&name=John&tags=ocaml&tags=web"
  in
  let normalized = Form.Urlencoded.normalize raw_params in

  let name = Form.Urlencoded.get "name" normalized in
  let colors = Form.Urlencoded.get_list "color" normalized in
  let tags = Form.Urlencoded.get_list "tags" normalized in

  Alcotest.(check (option string)) "Get single value" (Some "John") name;
  Alcotest.(check (list string)) "Get color list" [ "red"; "blue" ] colors;
  Alcotest.(check (list string)) "Get tags list" [ "ocaml"; "web" ] tags

(* Multipart tests *)

let test_multipart_get_part_from_empty () =
  let fields : Form.Multipart.t = [] in
  let result = Form.Multipart.get_part "name" fields in
  Alcotest.(check (option reject))
    "Get part from empty list"
    None
    (Option.map (fun _ -> ()) result)

let body_of_string s =
  let stream = Eio.Stream.create 2 in
  Eio.Stream.add stream (Some s);
  Eio.Stream.add stream None;
  stream

let test_multipart_get_part_existing () =
  let body = body_of_string "John" in
  let fields : Form.Multipart.t =
    [ ( "name"
      , { name = "name"; filename = None; content_type = "text/plain"; body } )
    ]
  in
  let result = Form.Multipart.get_part "name" fields in
  match result with
  | Some part ->
    Alcotest.(check string) "Name matches" "name" part.name;
    Alcotest.(check (option string)) "No filename" None part.filename
  | None -> Alcotest.fail "Expected to find part"

let test_multipart_get_field_from_empty () =
  let fields : Form.Multipart.t = [] in
  let result = Form.Multipart.get_field "name" fields in
  Alcotest.(check (option reject))
    "Get field from empty list"
    None
    (Option.map (fun _ -> ()) result)

let test_multipart_get_field_existing () =
  let body = body_of_string "John" in
  let fields : Form.Multipart.t =
    [ ( "name"
      , { name = "name"; filename = None; content_type = "text/plain"; body } )
    ]
  in
  let result = Form.Multipart.get_field "name" fields in
  match result with
  | Some value -> Alcotest.(check string) "Value matches" "John" value
  | None -> Alcotest.fail "Expected to find field"

let test_multipart_get_field_missing () =
  let body = Eio.Stream.create 2 in
  Eio.Stream.add body (Some "John");
  Eio.Stream.add body None;
  let fields : Form.Multipart.t =
    [ ( "name"
      , { name = "name"; filename = None; content_type = "text/plain"; body } )
    ]
  in
  let result = Form.Multipart.get_field "age" fields in
  Alcotest.(check (option reject))
    "Get missing field"
    None
    (Option.map (fun _ -> ()) result)

let test_multipart_get_all_parts () =
  let fields : Form.Multipart.t =
    [ ( "tag"
      , { name = "tag"
        ; filename = None
        ; content_type = "text/plain"
        ; body = body_of_string "ocaml"
        } )
    ; ( "name"
      , { name = "name"
        ; filename = None
        ; content_type = "text/plain"
        ; body = body_of_string "John"
        } )
    ; ( "tag"
      , { name = "tag"
        ; filename = None
        ; content_type = "text/plain"
        ; body = body_of_string "web"
        } )
    ]
  in
  let result = Form.Multipart.get_all_parts "tag" fields in
  Alcotest.(check int) "Number of parts" 2 (List.length result)

let test_multipart_get_all_fields () =
  let fields : Form.Multipart.t =
    [ ( "tag"
      , { name = "tag"
        ; filename = None
        ; content_type = "text/plain"
        ; body = body_of_string "ocaml"
        } )
    ; ( "name"
      , { name = "name"
        ; filename = None
        ; content_type = "text/plain"
        ; body = body_of_string "John"
        } )
    ; ( "tag"
      , { name = "tag"
        ; filename = None
        ; content_type = "text/plain"
        ; body = body_of_string "web"
        } )
    ]
  in
  let result = Form.Multipart.get_all_fields "tag" fields in
  Alcotest.(check (list string)) "Values match" [ "ocaml"; "web" ] result

let test_multipart_get_all_fields_empty () =
  let fields : Form.Multipart.t =
    [ ( "name"
      , { name = "name"
        ; filename = None
        ; content_type = "text/plain"
        ; body = body_of_string "John"
        } )
    ]
  in
  let result = Form.Multipart.get_all_fields "tag" fields in
  match result with
  | [] -> ()
  | _ -> Alcotest.fail "Should return empty list, got non-empty"

let boundary = "------------------------eb790219f130e103"

let multipart_content =
  "--"
  ^ boundary
  ^ "\r\n"
  ^ "Content-Disposition: form-data; name=\"description\"\r\n"
  ^ "\r\n"
  ^ "default"
  ^ "\r\n--"
  ^ boundary
  ^ "\r\n"
  ^ "Content-Disposition: form-data; name=\"file\"; filename=\"test.txt\"\r\n"
  ^ "Content-Type: text/plain\r\n"
  ^ "\r\n"
  ^ "here is some text"
  ^ "\r\n--"
  ^ boundary
  ^ "--\r\n"

let test_multipart_parsing () =
  let headers =
    Headers.of_list
      [ ( "Content-Type"
        , "multipart/form-data; \
           boundary=------------------------eb790219f130e103" )
      ]
  in
  let request =
    Request.make
      ~headers
      ~body:(Bytesrw.Bytes.Reader.of_string multipart_content)
      "/upload"
  in
  let result = Form.Multipart.parse request in
  match result with
  | Ok parsed -> Alcotest.(check int) "Parsed 2 parts" 2 (List.length parsed)
  | Error (`Msg msg) -> Alcotest.failf "Failed to parse multipart: %s" msg

let test_multipart_parsing_invalid () =
  let headers =
    Headers.of_list
      [ "Content-Type", "multipart/form-data; boundary=myboundary" ]
  in
  let request =
    Request.make
      ~headers
      ~body:
        (Bytesrw.Bytes.Reader.of_string "this is not valid multipart content")
      "/upload"
  in
  let result = Form.Multipart.parse request in
  match result with
  | Ok parsed ->
    Alcotest.failf
      "Invalid multipart should not parse, got %d parts"
      (List.length parsed)
  | Error (`Msg _) -> ()

let test_urlencoded_to_json () =
  let check name input expected =
    let json = Form.Urlencoded.(to_json (of_string input)) in
    Alcotest.(check string)
      name
      expected
      (Jsont_bytesrw.encode_string Jsont.json json |> Result.get_ok)
  in
  check "empty" "" {|{}|};
  check "flat" "a=1&b=2" {|{"a":"1","b":"2"}|};
  check
    "repeated keys collect in order"
    "a=1&b=2&a=3"
    {|{"a":["1","3"],"b":"2"}|};
  check "comma separated values" "a=1,2" {|{"a":["1","2"]}|};
  check "key without a value" "a" {|{"a":null}|};
  check "empty value" "a=" {|{"a":""}|};
  check "nested keys" "user[name]=x" {|{"user":{"name":"x"}}|};
  check "array keys" "tags[]=x&tags[]=y" {|{"tags":["x","y"]}|}

let check_json name input expected =
  let json = Form.Urlencoded.(to_json (of_string input)) in
  Alcotest.(check string)
    name
    expected
    (Jsont_bytesrw.encode_string Jsont.json json |> Result.get_ok)

let test_urlencoded_indices () =
  check_json "index" "a[0]=x&a[1]=y" {|{"a":["x","y"]}|};
  check_json "sparse index pads with null" "a[1]=x" {|{"a":[null,"x"]}|};
  check_json "nested sparse index" "c[2][1]=x" {|{"c":[null,null,{"1":"x"}]}|};
  check_json
    "element below an index is an object"
    "b[0][0]=1"
    {|{"b":[{"0":"1"}]}|};
  check_json
    "largest allowed gap: 20, plus one per key"
    "a[21]=x"
    ({|{"a":[|}
    ^ String.concat "," (List.init 21 (fun _ -> "null"))
    ^ {|,"x"]}|});
  check_json
    "gap beyond the limit is ignored"
    "a[23]=x&b=1"
    {|{"a":[],"b":"1"}|};
  check_json
    "indices in reverse order are all kept"
    (String.concat
       "&"
       (List.init 25 (fun i -> Printf.sprintf "a[%d]=%d" (24 - i) (24 - i))))
    ({|{"a":[|}
    ^ String.concat "," (List.init 25 (Printf.sprintf {|"%d"|}))
    ^ "]}");
  check_json "huge index is ignored" "a[99999999]=1" {|{"a":[]}|};
  check_json "non-numeric index after an index" "a[0]=1&a[x]=2" {|{"a":["1"]}|};
  check_json "negative index is an object key" "a[-1]=1" {|{"a":{"-1":"1"}}|};
  check_json "hex is not an index" "a[0x1]=1" {|{"a":{"0x1":"1"}}|};
  check_json
    "a later index fills a padded slot"
    "a[2]=c&a[0]=a&a[1][k]=b"
    {|{"a":["a",{"k":"b"},"c"]}|};
  check_json
    "more than ten indexed rows"
    (String.concat
       "&"
       (List.init 12 (fun i -> Printf.sprintf "r[%d][n]=%d" i i)))
    ({|{"r":[|}
    ^ String.concat "," (List.init 12 (Printf.sprintf {|{"n":"%d"}|}))
    ^ "]}");
  check_json
    "appended elements keep request order"
    "a[][y]=1&a[][x]=2"
    {|{"a":[{"y":"1"},{"x":"2"}]}|}

(* Small forms are grouped with a list, large ones with a table; both must
   agree, around the switch-over too. *)
let test_urlencoded_grouping_sizes () =
  let rng = Random.State.make [| 3 |] in
  for n = 0 to 40 do
    for _ = 1 to 50 do
      let params =
        List.init n (fun _ ->
          ( Printf.sprintf "k%d" (Random.State.int rng 6)
          , List.init (Random.State.int rng 3) (Printf.sprintf "v%d") ))
      in
      let expected =
        (* reference: first-seen key order, values concatenated in order *)
        List.fold_left
          (fun acc (k, _) ->
             if List.mem_assoc k acc then acc else acc @ [ k, [] ])
          []
          params
        |> List.map (fun (k, _) ->
          ( k
          , List.concat_map
              (fun (k', vs) -> if String.equal k k' then vs else [])
              params ))
      in
      let sorted =
        List.sort (fun (a, _) (b, _) -> String.compare a b) expected
      in
      Alcotest.(check (list (pair string (list string))))
        (Printf.sprintf "normalize, %d pairs" n)
        sorted
        (Form.Urlencoded.normalize params)
    done
  done

(* Every path is linear: these took seconds each when duplicates and array
   elements were appended with [@]. *)
let test_urlencoded_large_forms () =
  let n = 50_000 in
  let form f = String.concat "&" (List.init n f) in
  let length_of name json =
    match json with
    | Jsont.Object (members, _) ->
      (match
         List.find_map
           (fun ((k, _), v) -> if String.equal k name then Some v else None)
           members
       with
      | Some (Jsont.Array (items, _)) -> List.length items
      | _ -> -1)
    | _ -> -1
  in
  let to_json s = Form.Urlencoded.(to_json (of_string s)) in
  Alcotest.(check int)
    "appended"
    n
    (length_of "tags" (to_json (form (fun _ -> "tags[]=x"))));
  Alcotest.(check int)
    "indexed"
    n
    (length_of "items" (to_json (form (Printf.sprintf "items[%d][a]=x"))));
  Alcotest.(check int)
    "flat duplicates"
    n
    (length_of "a" (to_json (form (fun _ -> "a=x"))));
  Alcotest.(check int)
    "duplicates beside a nested key"
    n
    (length_of "a" (to_json (form (fun _ -> "a=x") ^ "&b[c]=y")));
  Alcotest.(check int)
    "normalize"
    1
    (List.length
       (Form.Urlencoded.normalize (List.init n (fun _ -> "a", [ "x" ]))))

let tests =
  List.map
    (fun (name, cases) -> Format.asprintf "Form: %s" name, cases)
    [ ( "to_json tests"
      , [ Alcotest.test_case "to_json" `Quick test_urlencoded_to_json
        ; Alcotest.test_case "array indices" `Quick test_urlencoded_indices
        ; Alcotest.test_case "large forms" `Quick test_urlencoded_large_forms
        ; Alcotest.test_case
            "grouping sizes"
            `Quick
            test_urlencoded_grouping_sizes
        ] )
    ; ( "of_string tests"
      , [ Alcotest.test_case "Empty string" `Quick test_of_string_empty
        ; Alcotest.test_case
            "Single parameter"
            `Quick
            test_of_string_single_param
        ; Alcotest.test_case
            "Multiple parameters"
            `Quick
            test_of_string_multiple_params
        ; Alcotest.test_case
            "Multiple values for same key"
            `Quick
            test_of_string_multiple_values
        ; Alcotest.test_case
            "URL-encoded characters"
            `Quick
            test_of_string_url_encoded_chars
        ; Alcotest.test_case "Empty value" `Quick test_of_string_empty_value
        ; Alcotest.test_case "Key without value" `Quick test_of_string_no_value
        ; Alcotest.test_case "Plus as space" `Quick test_of_string_plus_as_space
        ; Alcotest.test_case "Complex form" `Quick test_of_string_complex
        ] )
    ; ( "of_body tests"
      , [ Alcotest.test_case
            "Parse body successfully"
            `Quick
            test_of_body_success
        ; Alcotest.test_case "Parse empty body" `Quick test_of_body_empty
        ] )
    ; ( "of_query tests"
      , [ Alcotest.test_case "No query string" `Quick test_of_query_empty
        ; Alcotest.test_case
            "Single query parameter"
            `Quick
            test_of_query_single_param
        ; Alcotest.test_case
            "Multiple query parameters"
            `Quick
            test_of_query_multiple_params
        ; Alcotest.test_case
            "Multiple values for same parameter"
            `Quick
            test_of_query_multiple_values
        ; Alcotest.test_case
            "Encoded characters"
            `Quick
            test_of_query_encoded_chars
        ] )
    ; ( "normalize tests"
      , [ Alcotest.test_case "Empty list" `Quick test_normalize_empty
        ; Alcotest.test_case "No duplicates" `Quick test_normalize_single_key
        ; Alcotest.test_case
            "Duplicate keys"
            `Quick
            test_normalize_duplicate_keys
        ; Alcotest.test_case
            "Preserves value order"
            `Quick
            test_normalize_preserves_order_within_key
        ] )
    ; ( "get tests"
      , [ Alcotest.test_case "Existing key" `Quick test_get_existing_key
        ; Alcotest.test_case "Missing key" `Quick test_get_missing_key
        ; Alcotest.test_case "Empty value" `Quick test_get_empty_value
        ; Alcotest.test_case
            "First of multiple"
            `Quick
            test_get_first_of_multiple
        ] )
    ; ( "get_list tests"
      , [ Alcotest.test_case "Single value" `Quick test_get_list_single_value
        ; Alcotest.test_case
            "Multiple values"
            `Quick
            test_get_list_multiple_values
        ; Alcotest.test_case "Missing key" `Quick test_get_list_missing_key
        ; Alcotest.test_case
            "From normalized params"
            `Quick
            test_get_list_normalized
        ] )
    ; ( "integration tests"
      , [ Alcotest.test_case
            "Django-style workflow"
            `Quick
            test_django_style_workflow
        ] )
    ; ( "multipart tests"
      , [ Alcotest.test_case
            "Get part from empty"
            `Quick
            test_multipart_get_part_from_empty
        ; Alcotest.test_case
            "Get part existing"
            `Quick
            test_multipart_get_part_existing
        ; Alcotest.test_case
            "Get field from empty"
            `Quick
            test_multipart_get_field_from_empty
        ; Alcotest.test_case
            "Get field existing"
            `Quick
            test_multipart_get_field_existing
        ; Alcotest.test_case
            "Get field missing"
            `Quick
            test_multipart_get_field_missing
        ; Alcotest.test_case "Get all parts" `Quick test_multipart_get_all_parts
        ; Alcotest.test_case
            "Get all fields"
            `Quick
            test_multipart_get_all_fields
        ; Alcotest.test_case
            "Get all fields empty"
            `Quick
            test_multipart_get_all_fields_empty
        ; Alcotest.test_case "parsing multipart" `Quick test_multipart_parsing
        ; Alcotest.test_case
            "invalid multipart returns empty"
            `Quick
            test_multipart_parsing_invalid
        ] )
    ]
