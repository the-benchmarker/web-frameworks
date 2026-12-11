using Enigma;

var app = new EnigmaApp(new EnigmaOptions { Reactors = 0 });   // 0 = one reactor per CPU

app.Get("/", (req, res) => res.Send(""));
app.Get("/user/:id", (req, res) => res.Send(req.Param("id")!));
app.Post("/user", (req, res) => res.Send(""));

app.Listen(3000);