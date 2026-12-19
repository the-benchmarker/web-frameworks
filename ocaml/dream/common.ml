let bad () = Dream.empty `Bad_Request
let unsupported () = Dream.empty `Unsupported_Media_Type
let json value = Dream.json (Yojson.Safe.to_string value)

let valid_chars first last value =
  String.length value = 8 &&
  String.for_all (fun c -> c >= first && c <= last) value

let media_type request =
  match Dream.header request "Content-Type" with
  | None -> ""
  | Some value ->
      String.split_on_char ';' value |> List.hd |> String.trim |> String.lowercase_ascii
