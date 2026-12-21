//! the-benchmarker/web-frameworks v2 contract app on the CWIST Zig bindings.
//! See SCENARIO.md (v2 six-route scenario) for the contract.

const std = @import("std");
const cwist = @import("cwist");

const id_len = 8;
const seed_len = 8;
const serialization_items = 100;
const deserialization_items = 100;
const max_item_id = 1_000_000;

const allocator = std.heap.smp_allocator;

fn sendJson(res: cwist.Response, jb: cwist.JsonBuilder) void {
    const json = jb.raw() orelse return res.setStatus(500);
    res.addHeader("Content-Type", "application/json") catch return res.setStatus(500);
    res.setBody(json) catch res.setStatus(500);
}

/// The media type before any ';', trimmed and lowercased into `out`.
fn mediaType(req: cwist.Request, out: []u8) ?[]const u8 {
    const ct = req.header("Content-Type") orelse return null;
    const end = std.mem.indexOfScalar(u8, ct, ';') orelse ct.len;
    const t = std.mem.trim(u8, ct[0..end], " \t");
    if (t.len == 0 or t.len > out.len) return null;
    return std.ascii.lowerString(out[0..t.len], t);
}

fn isJsonMediaType(t: []const u8) bool {
    if (std.mem.eql(u8, t, "application/json") or std.mem.eql(u8, t, "text/x-json") or
        std.mem.eql(u8, t, "application/jsonrequest")) return true;
    // Structured syntax suffix: type/subtype+json (RFC 6839).
    const slash = std.mem.indexOfScalar(u8, t, '/') orelse return false;
    const sub = t[slash + 1 ..];
    return slash > 0 and sub.len > 5 and std.mem.endsWith(u8, sub, "+json");
}

fn hasQuery(req: cwist.Request) bool {
    const q = req.queryString() orelse return false;
    return q.len > 0;
}

fn empty(_: void, _: cwist.Request, _: cwist.Response) void {}

fn userId(_: void, req: cwist.Request, res: cwist.Response) void {
    const id = req.param("id") orelse return res.setStatus(400);
    if (id.len != id_len) return res.setStatus(400);
    for (id) |ch| if (!std.ascii.isDigit(ch)) return res.setStatus(400);

    const jb = cwist.JsonBuilder.init() catch return res.setStatus(500);
    defer jb.deinit();
    jb.beginObject(null) catch return res.setStatus(500);
    jb.addString("id", id) catch return res.setStatus(500);
    jb.endObject();
    sendJson(res, jb);
}

fn serialization(_: void, req: cwist.Request, res: cwist.Response) void {
    // Count the raw '&'-separated parameters before the query map collapses
    // repeated names.
    const q = req.queryString() orelse "";
    const count = if (q.len == 0) 0 else std.mem.count(u8, q, "&") + 1;
    if (count != 1) return res.setStatus(400);
    const seed = req.query("seed") orelse return res.setStatus(400);
    if (seed.len != seed_len) return res.setStatus(400);
    for (seed) |ch| if (ch < 'a' or ch > 'z') return res.setStatus(400);

    const jb = cwist.JsonBuilder.init() catch return res.setStatus(500);
    defer jb.deinit();
    jb.beginArray(null) catch return res.setStatus(500);
    for (0..serialization_items) |_| {
        jb.beginObject(null) catch return res.setStatus(500);
        jb.addString("seed", seed) catch return res.setStatus(500);
        jb.endObject();
    }
    jb.endArray();
    sendJson(res, jb);
}

/// The numeric value of a JSON number, or null for any other value.
fn number(v: std.json.Value) ?f64 {
    return switch (v) {
        .integer => |i| @floatFromInt(i),
        .float => |f| f,
        .number_string => |s| std.fmt.parseFloat(f64, s) catch null,
        else => null,
    };
}

/// Sum the item IDs, or null if the document does not match the schema.
fn checksumItems(root: std.json.Value) ?i64 {
    if (root != .object) return null;
    const items = root.object.get("items") orelse return null;
    if (items != .array or items.array.items.len != deserialization_items) return null;
    var sum: i64 = 0;
    for (items.array.items) |item| {
        if (item != .object) return null;
        const v = number(item.object.get("id") orelse return null) orelse return null;
        if (!(v >= 0 and v <= max_item_id) or @floor(v) != v) return null;
        sum += @intFromFloat(v);
    }
    return sum;
}

fn deserialization(_: void, req: cwist.Request, res: cwist.Response) void {
    var buf: [128]u8 = undefined;
    const t = mediaType(req, &buf) orelse return res.setStatus(415);
    if (!isJsonMediaType(t)) return res.setStatus(415);
    const body = req.body();
    if (hasQuery(req) or body.len == 0) return res.setStatus(400);

    const parsed = std.json.parseFromSlice(std.json.Value, allocator, body, .{}) catch
        return res.setStatus(400);
    defer parsed.deinit();
    const sum = checksumItems(parsed.value) orelse return res.setStatus(400);

    const jb = cwist.JsonBuilder.init() catch return res.setStatus(500);
    defer jb.deinit();
    jb.beginObject(null) catch return res.setStatus(500);
    jb.addInt("count", deserialization_items) catch return res.setStatus(500);
    jb.addInt("checksum", @intCast(sum)) catch return res.setStatus(500);
    jb.endObject();
    sendJson(res, jb);
}

fn upload(_: void, req: cwist.Request, res: cwist.Response) void {
    var buf: [128]u8 = undefined;
    const t = mediaType(req, &buf) orelse return res.setStatus(415);
    if (!std.mem.eql(u8, t, "multipart/form-data")) return res.setStatus(415);
    const form = req.multipart() catch return res.setStatus(400);
    defer form.deinit();

    // Exactly one uploaded file named "file". A part with filename="" is an
    // unselected file input; a "file" part without a filename is a text field.
    var file: ?cwist.Multipart.Field = null;
    var files: usize = 0;
    var text_file_field = false;
    var it = form.fields();
    while (it.next()) |f| {
        if (!std.mem.eql(u8, f.name, "file")) continue;
        if (f.filename) |name| {
            if (name.len > 0) {
                file = f;
                files += 1;
            }
        } else {
            text_file_field = true;
        }
    }
    if (text_file_field or files != 1) return res.setStatus(400);
    const data = file.?.data;

    var digest: [std.crypto.hash.sha2.Sha256.digest_length]u8 = undefined;
    std.crypto.hash.sha2.Sha256.hash(data, &digest, .{});
    const hex = std.fmt.bytesToHex(digest, .lower);
    var hexz: [hex.len + 1]u8 = undefined;
    @memcpy(hexz[0..hex.len], &hex);
    hexz[hex.len] = 0;

    const jb = cwist.JsonBuilder.init() catch return res.setStatus(500);
    defer jb.deinit();
    jb.beginObject(null) catch return res.setStatus(500);
    if (data.len > 0) {
        jb.addInt("first_byte", data[0]) catch return res.setStatus(500);
        jb.addInt("last_byte", data[data.len - 1]) catch return res.setStatus(500);
    } else {
        jb.addNull("first_byte") catch return res.setStatus(500);
        jb.addNull("last_byte") catch return res.setStatus(500);
    }
    jb.addString("checksum", hexz[0..hex.len :0]) catch return res.setStatus(500);
    jb.endObject();
    sendJson(res, jb);
}

pub fn main() !void {
    var app = try cwist.App.init();
    defer app.deinit();

    try app.get("/", {}, empty);
    try app.get("/user/:id", {}, userId);
    try app.post("/user", {}, empty);
    try app.get("/serialization", {}, serialization);
    try app.post("/deserialization", {}, deserialization);
    try app.post("/upload", {}, upload);
    try app.listenFromEnv(3000);
}
