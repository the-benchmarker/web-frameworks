from masonite.routes import Route

ROUTES = [
    Route.get("/", "UserController@index"),
    Route.get("/user/@id", "UserController@show"),
    Route.post("/user", "UserController@create"),
    Route.get("/serialization", "UserController@serialization"),
    Route.post("/deserialization", "UserController@deserialization"),
    Route.post("/upload", "UserController@upload"),
]
