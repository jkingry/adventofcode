using System.Reflection;

namespace AdventOfCode.Cli;

public class NorthPoleOptions
{
    public static string GetDefaultApiUserAgent()
    {
        var version = Assembly
            .GetExecutingAssembly()
            .GetCustomAttribute<AssemblyInformationalVersionAttribute>()?.InformationalVersion ?? "unknown";
        return $"github.com/{version} jkingry/adventofcode by joe-at-kingry.ca";
    }

    public int DefaultOutputs { get; set; } = 5;
    public string SessionFileName { get; set; } = ".adventofcode.session";

    /// <summary>
    /// Patterns for input folders, with {0} = year and {1} = day. The first pattern that matches an existing folder will be used.
    /// </summary>    
    public string[] InputFolderPatterns { get; set; } =
        [
            "{0:0000}/inputs/{1:00}",
            "y{0:0000}/inputs/day{1:00}",
            "inputs/{0:0000}/{1:00}",
            "inputs/Y{0:0000}/day{1:00}",
        ];

    public Dictionary<FileType, List<string>> FileNamePatterns { get; set; } =
        new()
        {
            [FileType.OfficialInput] = ["input.txt"],
            [FileType.ExampleInput] = ["example.txt"],
            [FileType.OtherInput] = ["other.txt"],
            [FileType.HtmlPage] = ["day.html"],
            [FileType.OfficialOutput] = ["input.s{2}.txt"],
            [FileType.ExampleOutput] = ["example.s{2}.txt"],
            [FileType.OtherOutput] = ["other.s{2}.txt"],
            [FileType.LatestResultJson] = ["latest.json"],
            [FileType.TimestampResultJson] = ["result-{3:yyyyMMddTHHmmss}.json"],
        };

    public string AdventOfCodeUrl { get; set; } = "https://adventofcode.com";
    public string ApiUserAgent { get; set; } = GetDefaultApiUserAgent();
    public TimeSpan RequestLimit { get; set; } = TimeSpan.FromSeconds(10.0);
    public int? DefaultYear { get; set; }
    public string ContestTimeZone { get; set; } = "America/Toronto";
    public DateTime ContestStartDate { get; set; } = new DateTime(2015, 12, 1, 0, 0, 0, DateTimeKind.Local);
    public int ContestDefaultEndDay { get; set; } = 25;
    public Dictionary<int, int> ContestEndDaysByYear { get; set; } = new()
    {
        [2025] = 12,
        [2026] = 12,
    };
    /// <summary>
    /// Directory holding the external solutions and Common/runners. If null, the first parent of the
    /// current directory which contains Common/runners.
    /// </summary>
    public string? ExternalRoot { get; set; }

    public TimeSpan ExternalTimeout { get; set; } = TimeSpan.FromMinutes(10);

    /// <summary>
    /// Languages of the external solutions, keyed by the folder under each year which holds them.
    /// </summary>
    public Dictionary<string, LanguageOptions> Languages { get; set; } = new(StringComparer.OrdinalIgnoreCase)
    {
        ["python"] = new()
        {
            Prefix = "py",
            Command = "uv run --locked --project {root} python {root}/Common/runners/python/aoc_runner.py",
            FilePattern = @"^(?i:day)(\d{2})\.py$",
            FunctionPattern = @"^def (run\w*)\s*\(",
            Environment = new()
            {
                ["PYTHONUTF8"] = "1",
                ["PYTHONDONTWRITEBYTECODE"] = "1",
                ["PYTHONHASHSEED"] = "0",
            },
            StartFailureHint = "Install uv (https://docs.astral.sh/uv/), or override the command with NorthPole__Languages__python__Command.",
        },
        // The harness does not build: run `zig build` after editing a solution.
        ["zig"] = new()
        {
            Prefix = "zig",
            Command = "{root}/zig-out/bin/{year}_day{day}",
            FilePattern = @"^(?i:day)(\d{2})\.zig$",
            FunctionPattern = @"^pub fn (run\w*)\s*\(",
            StartFailureHint = "Run `zig build` in the repository root.",
        },
    };

    public TimeZoneInfo GetContestTimeZone() => TimeZoneInfo.FindSystemTimeZoneById(ContestTimeZone);
}

public class LanguageOptions
{
    /// <summary>Prefix of the solution names.</summary>
    public string Prefix { get; set; } = "";

    /// <summary>
    /// Command line which starts the runner, to which the solution's path, function and options are appended.
    /// Split on spaces, honouring double quotes, before {root} (the external root), {year} and
    /// {day} (two digits) are replaced.
    /// </summary>
    public string Command { get; set; } = "";

    /// <summary>Case-sensitive pattern for solution file names, capturing the day.</summary>
    public string FilePattern { get; set; } = "";

    /// <summary>Multiline pattern matching each solution in a file, capturing its function name.</summary>
    public string FunctionPattern { get; set; } = "";

    public Dictionary<string, string> Environment { get; set; } = [];

    /// <summary>Appended to the error when the command cannot be started.</summary>
    public string StartFailureHint { get; set; } = "";
}
