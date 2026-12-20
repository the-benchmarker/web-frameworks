/// the-benchmarker/web-frameworks v2 contract app on the CWIST D bindings.
/// See SCENARIO.md (v2 six-route scenario) for the contract.
module app;

import cwist;

import std.algorithm.searching : all, count, endsWith;
import std.ascii : isDigit, toLower;
import std.digest : toHexString, LetterCase;
import std.digest.sha : sha256Of;
import std.functional : toDelegate;
import std.json : JSONException, JSONType, JSONValue, parseJSON;
import std.math : floor;
import std.string : indexOf, strip;

enum idLen = 8;
enum seedLen = 8;
enum serializationItems = 100;
enum deserializationItems = 100;
enum maxItemId = 1_000_000;

void sendJson(Response res, ref JsonBuilder jb)
{
    res.send(200, "application/json", jb.toString());
}

/// The media type before any ';', trimmed and lowercased; null when absent.
string mediaType(Request req)
{
    auto ct = req.header("Content-Type");
    if (ct is null)
        return null;
    auto semi = ct.indexOf(';');
    auto t = strip(semi < 0 ? ct : ct[0 .. semi], " \t");
    if (t.length == 0)
        return null;
    auto lower = new char[t.length];
    foreach (i, ch; t)
        lower[i] = toLower(ch);
    return cast(string) lower;
}

bool isJsonMediaType(string t)
{
    if (t == "application/json" || t == "text/x-json" || t == "application/jsonrequest")
        return true;
    // Structured syntax suffix: type/subtype+json (RFC 6839).
    auto slash = t.indexOf('/');
    if (slash <= 0)
        return false;
    auto sub = t[slash + 1 .. $];
    return sub.length > 5 && sub.endsWith("+json");
}

void empty(Request, Response)
{
}

void userId(Request req, Response res)
{
    auto id = req.pathParam("id");
    if (id.length != idLen || !id.all!isDigit)
        return res.status(400);
    auto jb = JsonBuilder.create();
    jb.beginObject().add("id", id).endObject();
    sendJson(res, jb);
}

void serialization(Request req, Response res)
{
    // Count the raw '&'-separated parameters before the query map collapses
    // repeated names.
    auto q = req.query();
    const params = q.length == 0 ? 0 : q.count('&') + 1;
    if (params != 1)
        return res.status(400);
    auto seed = req.queryParam("seed");
    if (seed.length != seedLen || !seed.all!(c => c >= 'a' && c <= 'z'))
        return res.status(400);
    auto jb = JsonBuilder.create();
    jb.beginArray();
    foreach (_; 0 .. serializationItems)
        jb.beginObject().add("seed", seed).endObject();
    jb.endArray();
    sendJson(res, jb);
}

/// The numeric value of a JSON number; false for any other value.
bool number(const JSONValue v, out double d)
{
    switch (v.type)
    {
    case JSONType.integer:
        d = v.integer;
        return true;
    case JSONType.uinteger:
        d = v.uinteger;
        return true;
    case JSONType.float_:
        d = v.floating;
        return true;
    default:
        return false;
    }
}

/// Sum the item IDs, or -1 if the document does not match the schema.
long checksumItems(const JSONValue root)
{
    if (root.type != JSONType.object)
        return -1;
    auto items = "items" in root.object;
    if (items is null || items.type != JSONType.array || items.array.length != deserializationItems)
        return -1;
    long sum = 0;
    foreach (item; items.array)
    {
        if (item.type != JSONType.object)
            return -1;
        auto id = "id" in item.object;
        double v;
        if (id is null || !number(*id, v))
            return -1;
        if (!(v >= 0 && v <= maxItemId) || floor(v) != v)
            return -1;
        sum += cast(long) v;
    }
    return sum;
}

void deserialization(Request req, Response res)
{
    auto t = mediaType(req);
    if (t is null || !isJsonMediaType(t))
        return res.status(415);
    auto body_ = req.body();
    if (req.query().length > 0 || body_.length == 0)
        return res.status(400);
    long sum = -1;
    try
        sum = checksumItems(parseJSON(cast(const(char)[]) body_));
    catch (JSONException)
        sum = -1;
    if (sum < 0)
        return res.status(400);
    auto jb = JsonBuilder.create();
    jb.beginObject().add("count", deserializationItems).add("checksum", cast(int) sum).endObject();
    sendJson(res, jb);
}

void upload(Request req, Response res)
{
    if (mediaType(req) != "multipart/form-data")
        return res.status(415);
    Multipart form;
    try
        form = req.multipart();
    catch (CwistException)
        return res.status(400);

    // Exactly one uploaded file named "file". A part with filename="" is an
    // unselected file input; a "file" part without a filename is a text field.
    const(ubyte)[] data;
    size_t files = 0;
    bool textFileField = false;
    foreach (f; form)
    {
        if (f.name != "file")
            continue;
        if (f.filename is null)
            textFileField = true;
        else if (f.filename.length > 0)
        {
            data = f.data;
            files++;
        }
    }
    if (textFileField || files != 1)
        return res.status(400);

    auto hex = toHexString!(LetterCase.lower)(sha256Of(data));
    auto jb = JsonBuilder.create();
    jb.beginObject();
    if (data.length > 0)
        jb.add("first_byte", cast(int) data[0]).add("last_byte", cast(int) data[$ - 1]);
    else
        jb.addNull("first_byte").addNull("last_byte");
    jb.add("checksum", hex[]).endObject();
    sendJson(res, jb);
}

void main()
{
    auto app = App.create();
    app.get("/", toDelegate(&empty));
    app.get("/user/:id", toDelegate(&userId));
    app.post("/user", toDelegate(&empty));
    app.get("/serialization", toDelegate(&serialization));
    app.post("/deserialization", toDelegate(&deserialization));
    app.post("/upload", toDelegate(&upload));
    app.listenEnv(3000);
}
