using System.ComponentModel;
using System.Diagnostics;
using System.Text;
using System.Text.Json;

namespace AdventOfCode.Cli;

/// <summary>
/// Runs a self-timing solution runner: input on stdin, JSON Lines protocol on stdout.
/// Failures are reported in <see cref="ExternalRunResult.Error"/> rather than thrown.
/// </summary>
internal static class ExternalProcess
{
    private const int StderrTailLines = 40;
    private const int MaxPart = 100;

    public record Request
    {
        /// <summary>The executable followed by all of its arguments.</summary>
        public required IReadOnlyList<string> Command { get; init; }
        public required IReadOnlyDictionary<string, string> Environment { get; init; }
        public required byte[] Input { get; init; }
        public required TimeSpan Timeout { get; init; }
        /// <summary>Buffer stderr, only reporting its tail on failure, instead of forwarding it.</summary>
        public required bool Silent { get; init; }
        /// <summary>Appended to the error when the command cannot be started.</summary>
        public required string StartFailureHint { get; init; }
    }

    public static ExternalRunResult Run(Request request) => RunAsync(request).GetAwaiter().GetResult();

    private static async Task<ExternalRunResult> RunAsync(Request request)
    {
        var startInfo = new ProcessStartInfo(request.Command[0])
        {
            RedirectStandardInput = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            StandardOutputEncoding = Encoding.UTF8,
            StandardErrorEncoding = Encoding.UTF8,
            UseShellExecute = false,
        };

        foreach (var argument in request.Command.Skip(1))
        {
            startInfo.ArgumentList.Add(argument);
        }

        foreach (var (key, value) in request.Environment)
        {
            startInfo.Environment[key] = value;
        }

        using var process = new Process { StartInfo = startInfo };

        try
        {
            process.Start();
        }
        catch (Exception ex) when (ex is Win32Exception or FileNotFoundException)
        {
            return Failure($"Could not start '{request.Command[0]}': {ex.Message}\n{request.StartFailureHint}");
        }

        var errorTail = new Queue<string>();

        // Both output pipes must be drained while writing and waiting, or a full pipe deadlocks.
        var stdout = process.StandardOutput.ReadToEndAsync();
        var stderr = ReadErrorAsync(process.StandardError, request.Silent, errorTail);
        var stdin = WriteInputAsync(process.StandardInput.BaseStream, request.Input);

        using var timeout = new CancellationTokenSource(request.Timeout);

        try
        {
            await Task.WhenAll(stdin, stdout, stderr, process.WaitForExitAsync(timeout.Token))
                .WaitAsync(timeout.Token);
        }
        catch (OperationCanceledException)
        {
            process.Kill(entireProcessTree: true);
            return Failure(WithTail($"Timed out after {request.Timeout}.", request.Silent, errorTail));
        }

        return Parse(await stdout, process.ExitCode, request.Silent, errorTail);
    }

    private static async Task WriteInputAsync(Stream stdin, byte[] input)
    {
        try
        {
            await stdin.WriteAsync(input);
            stdin.Close();
        }
        catch (IOException)
        {
            // The process exited without reading all of its input; its exit code says why.
        }
    }

    private static async Task ReadErrorAsync(StreamReader stderr, bool silent, Queue<string> tail)
    {
        while (await stderr.ReadLineAsync() is { } line)
        {
            if (!silent)
            {
                Console.Error.WriteLine(line);
                continue;
            }

            lock (tail)
            {
                tail.Enqueue(line);

                if (tail.Count > StderrTailLines)
                {
                    tail.Dequeue();
                }
            }
        }
    }

    private static ExternalRunResult Parse(string stdout, int exitCode, bool silent, Queue<string> errorTail)
    {
        var outputs = new SortedDictionary<int, string?>();
        ProtocolLine? timing = null;
        string? error = null;

        foreach (var text in stdout.Split('\n', StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries))
        {
            ProtocolLine? line;

            try
            {
                line = JsonSerializer.Deserialize(text, SourceGenerationContext.Default.ProtocolLine);
            }
            catch (JsonException)
            {
                return Failure(WithTail($"Invalid protocol line: {text}", silent, errorTail));
            }

            // Unknown types are ignored, so that the protocol can be extended.
            switch (line?.Type)
            {
                case "output" when line.Part is >= 1 and <= MaxPart:
                    outputs[line.Part.Value] = line.Value;
                    break;
                case "output":
                    error = $"Output part {line.Part} is out of range.";
                    break;
                case "timing":
                    timing = line;
                    break;
                case "error":
                    error = $"{line.Message}\n{line.Traceback}".TrimEnd();
                    break;
            }
        }

        if (error == null && exitCode != 0)
        {
            error = $"Process exited with code {exitCode}.";
        }

        if (error == null && timing is not { TotalNs: not null, Repeats: > 0 })
        {
            error = "Process did not report a timing.";
        }

        if (error != null)
        {
            return Failure(WithTail(error, silent, errorTail));
        }

        var results = new string?[outputs.Count > 0 ? outputs.Keys.Max() : 0];

        foreach (var (part, value) in outputs)
        {
            results[part - 1] = value;
        }

        return new ExternalRunResult
        {
            Outputs = results,
            TotalMs = timing!.TotalNs!.Value / 1e6,
            Repeats = timing.Repeats!.Value,
            SamplesMs = timing.SamplesNs?.Select(ns => ns / 1e6).ToArray(),
            AllocatedBytes = timing.AllocBytes,
        };
    }

    private static string WithTail(string error, bool silent, Queue<string> errorTail)
    {
        if (!silent)
        {
            return error;   // stderr has already been shown
        }

        lock (errorTail)
        {
            return errorTail.Count == 0 ? error : $"{error}\n--- stderr ---\n{string.Join('\n', errorTail)}";
        }
    }

    private static ExternalRunResult Failure(string error) => new()
    {
        Outputs = [],
        TotalMs = 0,
        Repeats = 1,
        Error = error,
    };
}
