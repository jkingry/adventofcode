using System.Text.Json.Serialization;

namespace AdventOfCode.Cli;

public class InvalidSessionFileException : Exception
{
    public InvalidSessionFileException(string message) : base(message) { }
}

public delegate void OutputThunk(int part, string output);

public delegate void SolveThunk(byte[] input, Action<int, string> output);

public record ExternalRunResult
{
    public required string?[] Outputs { get; init; }   // index = part-1
    public required double TotalMs { get; init; }
    public required int Repeats { get; init; }
    public double[]? SamplesMs { get; init; }
    public long? AllocatedBytes { get; init; }
    public string? Error { get; init; }
}

/// <summary>
/// Runs a solution which does its own timing. With <paramref name="bench"/> the solution chooses
/// how often to run, ignoring <paramref name="repeats"/>, and returns every sample.
/// </summary>
public delegate ExternalRunResult SelfTimedThunk(byte[] input, int repeats, bool silent, bool bench = false);

/// <summary>One line of the JSON Lines protocol written by an external runner.</summary>
internal record ProtocolLine
{
    [JsonPropertyName("type")] public string? Type { get; init; }
    [JsonPropertyName("protocol")] public int? Protocol { get; init; }
    [JsonPropertyName("part")] public int? Part { get; init; }
    [JsonPropertyName("value")] public string? Value { get; init; }
    [JsonPropertyName("repeats")] public int? Repeats { get; init; }
    [JsonPropertyName("total_ns")] public long? TotalNs { get; init; }
    [JsonPropertyName("samples_ns")] public long[]? SamplesNs { get; init; }
    [JsonPropertyName("alloc_bytes")] public long? AllocBytes { get; init; }
    [JsonPropertyName("message")] public string? Message { get; init; }
    [JsonPropertyName("traceback")] public string? Traceback { get; init; }
}

// The subset of BenchmarkDotNet's JSON report which .github/scripts/benchmark_site.py reads.
internal record BenchmarkReport
{
    public required List<BenchmarkEntry> Benchmarks { get; init; }
}

internal record BenchmarkEntry
{
    public required string Method { get; init; }
    public required BenchmarkStatistics Statistics { get; init; }
    /// <summary>Null when the runner does not measure allocations.</summary>
    public BenchmarkMemory? Memory { get; init; }
}

/// <summary>Times in nanoseconds.</summary>
internal record BenchmarkStatistics
{
    public required double Mean { get; init; }
    public required double StandardDeviation { get; init; }
}

internal record BenchmarkMemory
{
    public long BytesAllocatedPerOperation { get; init; }
}

public record Solution
{
    public required int Year { get; init; }
    public required int Day { get; init; }
    public required string Name { get; init; }
    /// <summary>Set for in-process solutions, which the harness times.</summary>
    public SolveThunk? Run { get; init; }

    /// <summary>Set for out-of-process solutions, which are timed by their runner rather than the harness.</summary>
    public SelfTimedThunk? RunSelfTimed { get; init; }

    public override string ToString() => $"{Year}:{Day}";
}

public record PartOutput
{
    public required ResultType Result { get; init; }
    public required string? ResultText { get; init; }
}

public record SolutionOutputs
{
    public required int Year { get; init; }
    public required int Day { get; init; }
    public required string Name { get; init; }
    public required PartOutput[] PartOutputs { get; init; }
    public required double ElapsedMs { get; init; }
}

public record LatestSolutionOutputs
{
    public required int Year { get; init; }
    public required int Day { get; init; }
    public required string Name { get; init; }
    public required Dictionary<int, PartOutput> PartOutputs { get; init; }
}

public record LatestSolutionFile
{
    public List<LatestSolutionOutputs> Solutions { get; init; } = [];
}

public record SolutionFile
{
    public string? InformationVersion { get; init; }
    public string? BuildConfiguration { get; init; }
    public DateTime Timestamp { get; init; } = DateTime.UtcNow;
    public List<SolutionOutputs> Solutions { get; init; } = [];
}

[JsonSourceGenerationOptions(WriteIndented = true, Converters = [typeof(JsonStringEnumConverter<ResultType>)])]
[JsonSerializable(typeof(SolutionFile))]
[JsonSerializable(typeof(LatestSolutionFile))]
[JsonSerializable(typeof(ProtocolLine))]
[JsonSerializable(typeof(BenchmarkReport))]
internal partial class SourceGenerationContext : JsonSerializerContext { }
