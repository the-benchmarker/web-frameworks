open Common

let user_info request =
  let id = Dream.param request "id" in
  if valid_chars '0' '9' id then json (`Assoc ["id", `String id]) else bad ()
