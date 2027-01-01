using System.Text.Json.Serialization;

namespace web;

public sealed record User(string Id);

public readonly record struct SeedItem(string Seed);

public sealed record ItemSummary(int Count, long Checksum);

public sealed record UploadSummary(byte? FirstByte, byte? LastByte, string Checksum);

[JsonSourceGenerationOptions(PropertyNamingPolicy = JsonKnownNamingPolicy.SnakeCaseLower)]
[JsonSerializable(typeof(object))]
[JsonSerializable(typeof(User))]
[JsonSerializable(typeof(SeedItem[]))]
[JsonSerializable(typeof(ItemSummary))]
[JsonSerializable(typeof(UploadSummary))]
public sealed partial class ModelContext : JsonSerializerContext;
