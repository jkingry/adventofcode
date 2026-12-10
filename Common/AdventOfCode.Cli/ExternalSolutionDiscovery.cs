using System.CommandLine.Parsing;
using System.Globalization;
using System.Text.RegularExpressions;

namespace AdventOfCode.Cli;

/// <summary>
/// Finds the out-of-process solutions, in <c>{root}/{year}/{language}/DayNN.*</c>.
/// </summary>
internal static partial class ExternalSolutionDiscovery
{
    [GeneratedRegex(@"^20\d{2}$")]
    private static partial Regex YearFolder();

    /// <summary>True for names given to external solutions. .NET solution names always start with "run".</summary>
    public static bool IsExternalName(NorthPoleOptions options, string name) =>
        options.Languages.Values.Any(l => name.StartsWith($"{l.Prefix}_", StringComparison.Ordinal));

    public static IEnumerable<Solution> Discover(NorthPoleOptions options)
    {
        var root = options.ExternalRoot ?? NorthPole.GetDirectoryParents(Directory.GetCurrentDirectory())
            .FirstOrDefault(dir => Directory.Exists(Path.Combine(dir, "Common", "runners")));

        if (root == null || !Directory.Exists(root))
        {
            yield break;
        }

        root = Path.GetFullPath(root);

        foreach (var yearPath in Directory.GetDirectories(root).Order(StringComparer.Ordinal))
        {
            var yearName = Path.GetFileName(yearPath);

            if (!YearFolder().IsMatch(yearName))
            {
                continue;
            }

            var year = int.Parse(yearName, CultureInfo.InvariantCulture);

            foreach (var (folderName, language) in options.Languages)
            {
                var folder = Path.Combine(yearPath, folderName);

                if (!Directory.Exists(folder))
                {
                    continue;
                }

                foreach (var path in Directory.GetFiles(folder).Order(StringComparer.Ordinal))
                {
                    var file = Regex.Match(Path.GetFileName(path), language.FilePattern);

                    if (!file.Success)
                    {
                        continue;
                    }

                    var day = int.Parse(file.Groups[1].Value, CultureInfo.InvariantCulture);
                    var functions = Regex.Matches(File.ReadAllText(path), language.FunctionPattern, RegexOptions.Multiline)
                        .Select(m => m.Groups[1].Value)
                        .Distinct();

                    foreach (var function in functions)
                    {
                        yield return CreateSolution(options, root, language, year, day, path, function);
                    }
                }
            }
        }
    }

    private static Solution CreateSolution(
        NorthPoleOptions options, string root, LanguageOptions language, int year, int day, string path, string function)
    {
        ExternalRunResult RunSelfTimed(byte[] input, int repeats, bool silent, bool bench)
        {
            List<string> command =
            [
                // Replacing after splitting keeps a root containing spaces as one argument.
                .. CommandLineParser.SplitCommandLine(language.Command).Select(part => part
                    .Replace("{root}", root)
                    .Replace("{year}", year.ToString(CultureInfo.InvariantCulture))
                    .Replace("{day}", day.ToString("00", CultureInfo.InvariantCulture))),
                path,
                function,
                "--repeats",
                repeats.ToString(CultureInfo.InvariantCulture),
            ];

            if (bench)
            {
                command.Add("--bench");
            }

            return ExternalProcess.Run(new ExternalProcess.Request
            {
                Command = command,
                Environment = language.Environment,
                Input = input,
                Timeout = options.ExternalTimeout,
                Silent = silent,
                StartFailureHint = language.StartFailureHint,
            });
        }

        return new Solution
        {
            Year = year,
            Day = day,
            Name = $"{language.Prefix}_{function}",
            RunSelfTimed = RunSelfTimed,
        };
    }
}
