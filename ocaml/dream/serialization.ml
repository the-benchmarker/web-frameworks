open Common

let serialization request =
  match Dream.all_queries request with
  | ["seed", seed] when valid_chars 'a' 'z' seed ->
      json (`List (List.init 100 (fun _ -> `Assoc ["seed", `String seed])))
  | _ -> bad ()
