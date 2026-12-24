open Lwt.Infix
open Common

let json_media_type media =
  media = "application/json" || media = "text/x-json" ||
  media = "application/jsonrequest" ||
  (match String.split_on_char '/' media with
   | [kind; subtype] -> kind <> "" && String.length subtype > 5 && String.ends_with ~suffix:"+json" subtype
   | _ -> false)

let item_id = function
  | `Assoc fields ->
      (match List.assoc_opt "id" fields with
       | Some (`Int n) when n >= 0 && n <= 1_000_000 -> Some n
       | Some (`Float n) when n >= 0. && n <= 1_000_000. && Float.is_integer n -> Some (int_of_float n)
       | _ -> None)
  | _ -> None

let deserialization request =
  if not (json_media_type (media_type request)) then unsupported ()
  else if Dream.all_queries request <> [] then bad ()
  else
    Lwt.catch (fun () ->
      Dream.body request >>= fun body ->
      let document = Yojson.Safe.from_string body in
      match document with
      | `Assoc fields ->
          (match List.assoc_opt "items" fields with
           | Some (`List items) when List.length items = 100 ->
               let ids = List.filter_map item_id items in
               if List.length ids <> 100 then bad ()
               else json (`Assoc ["count", `Int 100; "checksum", `Int (List.fold_left ( + ) 0 ids)])
           | _ -> bad ())
      | _ -> bad ()) (fun _ -> bad ())
