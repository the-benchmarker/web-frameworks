module.exports.routes = {
  "GET /": { action: "benchmark/home" },
  "GET /user/:id": { action: "benchmark/user" },
  "POST /user": { action: "benchmark/createUser" },
  "GET /serialization": { action: "benchmark/serialize" },
  "POST /deserialization": { action: "benchmark/deserialize" },
  "POST /upload": { action: "benchmark/upload" },
};
