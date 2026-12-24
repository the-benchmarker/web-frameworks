let () =
  Dream.initialize_log ~enable:false ();
  let open Dream in
  run ~interface:"0.0.0.0" ~port:3000 ~greeting:false
  @@ router [ get "/" (fun _ -> empty `OK); get "/user/:id" User.user_info;
              post "/user" (fun _ -> empty `OK); get "/serialization" Serialization.serialization;
              post "/deserialization" Deserialization.deserialization; post "/upload" Upload.upload_file ]
