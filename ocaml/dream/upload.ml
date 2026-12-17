open Lwt.Infix
open Common

(* Dream's multipart parser may return completed parts even if the body ends
   before the closing delimiter. Check for that delimiter before parsing. *)
let has_closing_boundary request body =
  let open Multipart_form.Content_type in
  match Dream.header request "Content-Type" with
  | None -> false
  | Some header ->
      (match of_string (header ^ "\r\n") with
       | Error _ -> false
       | Ok content_type ->
           (match List.find_opt (fun (name, _) -> String.lowercase_ascii name = "boundary") content_type.parameters with
            | Some (_, (Parameters.String boundary | Parameters.Token boundary)) when boundary <> "" ->
                let delimiter = "\r\n--" ^ boundary ^ "--" in
                let len = String.length body and dlen = String.length delimiter in
                let rec find i =
                  if i + dlen > len then false
                  else if body.[i] = '\r' && String.sub body i dlen = delimiter &&
                          (i + dlen = len || (i + dlen + 2 <= len && String.sub body (i + dlen) 2 = "\r\n"))
                  then true else find (i + 1)
                in find 0
            | _ -> false))

let upload_file request =
  if media_type request <> "multipart/form-data" then unsupported ()
  else
    Lwt.catch (fun () ->
      Dream.body request >>= fun body ->
      if not (has_closing_boundary request body) then bad () else
      let () = Dream.set_body request body in
      Dream.multipart ~csrf:false request >>= function
      | `Ok fields ->
          let parts = Option.value ~default:[] (List.assoc_opt "file" fields) in
          let parts = List.filter (function Some "", _ -> false | _ -> true) parts in
          (match parts with
           | [Some _, contents] ->
               let length = String.length contents in
               let byte n = if length = 0 then `Null else `Int (Char.code contents.[n]) in
               let checksum = Digestif.SHA256.(to_hex (digest_string contents)) in
               json (`Assoc ["first_byte", byte 0; "last_byte", byte (length - 1); "checksum", `String checksum])
           | _ -> bad ())
      | _ -> bad ()) (fun _ -> bad ())

