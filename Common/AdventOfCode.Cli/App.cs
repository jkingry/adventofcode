using System.CommandLine;
using System.Reflection;
using System.Text;
using System.Text.Json;

using BenchmarkDotNet.Configs;
using BenchmarkDotNet.Exporters.Json;
using BenchmarkDotNet.Jobs;

using BenchmarkDotNet.Running;

using Spectre.Console;

namespace AdventOfCode.Cli;

public static class App
{
    public static NorthPole? NorthPole { get; private set; }

    internal static async Task<int> RunCommand(IEnumerable<Solution> solutions, InputType inputTypeOption, CancellationToken cancellationToken = default)
    {
        var options = new RunOptions
        {
            InputType = inputTypeOption
        };

        AnsiConsole.MarkupLine(
            "{0,4}:{1,3} {2,11} {3,8} {4,4} {5,7} {6}",
            "Year", "Day", "Method", "Time", "Part", "Status", "Value");

        foreach (var solution in solutions)
        {
            if (NorthPole == null)
            {
                throw new InvalidOperationException("NorthPole is not initialized.");
            }

            AnsiConsole.MarkupInterpolated(
                $"{solution.Year,4:0000}:{solution.Day,-3:00} {solution.Name,11}");

            var output = await NorthPole.RunAsync(solution, options);

            var result = output.PartOutputs[0].Result;
            var actual = output.PartOutputs[0].ResultText;

            AnsiConsole.MarkupLineInterpolated($" {output.ElapsedMs,8:0.000} {1,4} {result,7} {actual}");

            for (var part = 1; part < output.PartOutputs.Length; ++part)
            {
                result = output.PartOutputs[part].Result;
                actual = output.PartOutputs[part].ResultText;

                AnsiConsole.MarkupLineInterpolated($"{string.Empty,29} {part + 1,4} {result,7} {actual}");
            }
        }

        return 0;
    }

    internal static int BenchCommand(IEnumerable<Solution> selected, string[] args)
    {
        var previousResults = NorthPole?.GetPreviousResults(selected) ?? throw new InvalidOperationException("NorthPole is not initialized.");

        // complete days
        var completed = previousResults
            .Where(s => s.PartOutputs.All(p => p.Result == ResultType.Ok))
            .Select(s => (s.Year, s.Day, s.Name))
            .ToHashSet();

        // BenchmarkDotNet covers the in-process solutions of the selected days.
        var inProcessDays = selected
            .Where(s => s.RunSelfTimed == null)
            .Select(s => (s.Year, s.Day))
            .ToHashSet();

        var inProcess = completed
            .Where(s => inProcessDays.Contains((s.Year, s.Day)) && !ExternalSolutionDiscovery.IsExternalName(NorthPole.Options, s.Name))
            .Select(s => $"Run{s.Year}_{s.Day}_{s.Name}")
            .ToHashSet();

        var external = selected
            .Where(s => s.RunSelfTimed != null && completed.Contains((s.Year, s.Day, s.Name)))
            .ToList();

        if (inProcess.Count == 0 && external.Count == 0)
        {
            AnsiConsole.MarkupLine("No completed solutions found to benchmark.");
            return 0;
        }

        var invalid = false;
        var measured = false;

        if (inProcess.Count > 0)
        {
            var config = ManualConfig.Create(DefaultConfig.Instance)
                .AddFilter(new BenchmarkDotNet.Filters.NameFilter(name => inProcess.Contains(name)))
                .AddExporter(JsonExporter.Full);

            var summaries = BenchmarkRunner.Run(
                Assembly.GetEntryAssembly() ?? throw new InvalidOperationException(),
                config,
                args);

            invalid = summaries.Any(s => s.HasCriticalValidationErrors);
            measured = summaries.SelectMany(s => s.Reports).Any(r => r.Success);
        }

        if (external.Count > 0)
        {
            measured |= BenchExternal(external) > 0;
        }

        // individual failures are tolerated, but a run that measured nothing is broken
        return invalid || !measured ? 1 : 0;
    }

    /// <summary>
    /// Benchmarks self-timed solutions, writing a report shaped like BenchmarkDotNet's.
    /// </summary>
    /// <returns>The number of solutions measured.</returns>
    private static int BenchExternal(IReadOnlyList<Solution> solutions)
    {
        var northPole = NorthPole ?? throw new InvalidOperationException("NorthPole is not initialized.");
        var report = new BenchmarkReport { Benchmarks = [] };

        var table = new Table()
            .AddColumn("Method")
            .AddColumn(new TableColumn("Mean").RightAligned())
            .AddColumn(new TableColumn("StdDev").RightAligned())
            .AddColumn(new TableColumn("N").RightAligned())
            .AddColumn(new TableColumn("Allocated").RightAligned());

        foreach (var solution in solutions)
        {
            var method = $"Run{solution.Year}_{solution.Day}_{solution.Name}";
            AnsiConsole.MarkupLineInterpolated($"Benchmarking {method}");

            var input = northPole.Client.GetInputAsync(InputType.Official, solution.Year, solution.Day)
                .GetAwaiter().GetResult();
            var result = solution.RunSelfTimed!(Encoding.UTF8.GetBytes(input ?? string.Empty), 1, true, bench: true);

            if (result.Error != null || result.SamplesMs is not { Length: > 0 } samples)
            {
                AnsiConsole.MarkupLineInterpolated($"[red]{method} failed: {result.Error ?? "no samples reported"}[/]");
                continue;
            }

            var mean = samples.Average() * 1e6;
            var stdDev = samples.Length > 1
                ? Math.Sqrt(samples.Sum(ms => Math.Pow(ms * 1e6 - mean, 2)) / (samples.Length - 1))
                : 0.0;

            report.Benchmarks.Add(new BenchmarkEntry
            {
                Method = method,
                Statistics = new BenchmarkStatistics { Mean = mean, StandardDeviation = stdDev },
                Memory = result.AllocatedBytes is { } allocated
                    ? new BenchmarkMemory { BytesAllocatedPerOperation = allocated }
                    : null,
            });

            table.AddRow(
                Markup.Escape(method),
                $"{mean / 1e6:0.000} ms",
                $"{stdDev / 1e6:0.000} ms",
                $"{samples.Length}",
                result.AllocatedBytes is { } bytes ? $"{bytes:N0} B" : "-");
        }

        AnsiConsole.Write(table);

        var folder = Path.Combine("BenchmarkDotNet.Artifacts", "results");
        Directory.CreateDirectory(folder);
        var path = Path.Combine(folder, "AdventOfCode.External-report.json");
        File.WriteAllText(path, JsonSerializer.Serialize(report, SourceGenerationContext.Default.BenchmarkReport));
        AnsiConsole.MarkupLineInterpolated($"External report: {path}");

        return report.Benchmarks.Count;
    }

    internal static async Task<int> TestCommand(IEnumerable<Solution> selected, IEnumerable<Solution> possible, int repeats = 1, bool fastestOnly = false, bool completeOnly = false, CancellationToken cancellationToken = default)
    {
        if (NorthPole == null)
        {
            throw new InvalidOperationException("NorthPole is not initialized.");
        }

        IReadOnlyList<SolutionOutputs>? previousResults = null;

        if (completeOnly)
        {
            previousResults ??= NorthPole?.GetPreviousResults(selected) ?? throw new InvalidOperationException("NorthPole is not initialized.");

            // complete days
            var completed = previousResults
                .Where(s => s.PartOutputs.All(p => p.Result == ResultType.Ok))
                .Select(s => (s.Year, s.Day, s.Name))
                .ToHashSet();

            selected = selected.Where(s => completed.Contains((s.Year, s.Day, s.Name)));
        }

        if (fastestOnly)
        {
            previousResults ??= NorthPole?.GetPreviousResults(selected) ?? throw new InvalidOperationException("NorthPole is not initialized.");

            var fastest = previousResults
                .GroupBy(s => (s.Year, s.Day))
                // A solution which failed outright has no meaningful time, so only pick it if all did.
                .Select(g => g
                    .OrderBy(s => s.PartOutputs.All(p => p.Result == ResultType.Missing))
                    .ThenBy(s => s.ElapsedMs)
                    .First())
                .Select(g => (g.Year, g.Day, g.Name))
                .ToHashSet();

            selected = selected.Where(s => fastest.Contains((s.Year, s.Day, s.Name)));
        }

        var options = new RunOptions
        {
            Repeats = repeats,
            SilentOutput = true,
        };

        string PartOutputsToString(PartOutput[] outputs)
        {
            var result = new char[outputs.Length];
            for (var i = 0; i < outputs.Length; i++)
            {
                result[i] = outputs[i].Result switch
                {
                    ResultType.Ok => '✅',
                    ResultType.Error => '❌',
                    _ => '❔',
                };
            }

            return new string(result);
        }

        string MultipleToString(double slowMs, double fastMs)
        {
            var factor = slowMs / fastMs;

            if (factor < 2.0)
            {
                var percent = 100.0 * (factor - 1.0);
                return $"{percent:0.00}%";
            }

            return $"x{factor:0.00}";
        }

        var fastestTotalMs = 0.0;
        var slowestTotalMs = 0.0;
        var outputs = new List<SolutionOutputs>();

        AnsiConsole.WriteLine("By day:");
        AnsiConsole.WriteLine("{0,4} {1,3} {2,9} {3,-3}", "Year", "Day", "Time", "[S]");

        bool IsAllOk(SolutionOutputs output)
        {
            return output.PartOutputs.All(p => p.Result == ResultType.Ok);
        }

        var runTimestamp = DateTime.UtcNow;


        foreach (var day in selected.GroupBy(s => (s.Year, s.Day)).OrderBy(g => g.Key))
        {
            var fastestMs = double.PositiveInfinity;
            var slowestMs = double.NegativeInfinity;
            var success = false;

            var latestResult = new LatestSolutionFile();
            var (InformationVersion, BuildConfiguration) = NorthPole.GetBuildInformation();
            var fullResult = new SolutionFile
            {
                InformationVersion = InformationVersion,
                BuildConfiguration = BuildConfiguration,
                Timestamp = runTimestamp
            };

            foreach (var solution in day)
            {
                var output = await NorthPole.RunAsync(solution, options);

                outputs.Add(output);

                var formatString = fastestMs < double.PositiveInfinity
                    ? "{0,4} {1,3} {2,9:0.000} {3,-3} {4} {5}"
                    : "{0,4} {1,3} {2,9:0.000} {3,-3} {4}";

                AnsiConsole.WriteLine(formatString,
                    output.Year,
                    output.Day,
                    output.ElapsedMs,
                    PartOutputsToString(output.PartOutputs),
                    output.Name,
                    MultipleToString(output.ElapsedMs, fastestMs));

                if (IsAllOk(output))
                {
                    success = true;
                    fastestMs = Math.Min(fastestMs, output.ElapsedMs);
                    slowestMs = Math.Max(slowestMs, output.ElapsedMs);
                }

                fullResult.Solutions.Add(output);
                latestResult.Solutions.Add(new LatestSolutionOutputs
                {
                    Year = output.Year,
                    Day = output.Day,
                    Name = output.Name,
                    PartOutputs = output.PartOutputs
                        .Select((value, index) => (value, index))
                        .ToDictionary(k => k.index + 1, v => v.value)
                });
            }

            if (success)
            {
                fastestTotalMs += fastestMs;
                slowestTotalMs += slowestMs;
            }

            var latestResultJson = JsonSerializer.Serialize(
                latestResult, SourceGenerationContext.Default.LatestSolutionFile);
            var latestJsonPath = NorthPole.GetCachePath(FileType.LatestResultJson, day.Key.Year, day.Key.Day);
            File.WriteAllText(latestJsonPath, latestResultJson);

            var timestampResultJson = JsonSerializer.Serialize(
                fullResult, SourceGenerationContext.Default.SolutionFile);
            var timestampJsonPath = NorthPole.GetCachePath(FileType.TimestampResultJson, day.Key.Year, day.Key.Day, null, runTimestamp);
            File.WriteAllText(timestampJsonPath, timestampResultJson);
        }

        var byFastestTime = outputs
            .Where(IsAllOk)
            .GroupBy(o => (o.Year, o.Day))
            .Select(o => o.MinBy(o => o.ElapsedMs) ?? throw new InvalidOperationException("No min found"))
            .OrderBy(o => o.ElapsedMs)
            .Index()
            .ToList();

        // Every selected day can be incomplete, leaving nothing to chart.
        if (byFastestTime.Count > 0)
        {
            var chart = new BarChart().Label("By (fastest) time").Width(60);
            var minTime = byFastestTime.Min(o => o.Item.ElapsedMs);
            var maxTime = byFastestTime.Max(o => o.Item.ElapsedMs);

            foreach (var (index, output) in byFastestTime)
            {
                var color = GetColor(1.0 - (1.0 * (output.ElapsedMs - minTime) / (maxTime - minTime)));

                chart.AddItem(
                    $"[bold]{index + 1,7}[/] [green]{output.Year}[/] {output.Day,2}",
                    output.ElapsedMs,
                    color);
            }

            AnsiConsole.WriteLine();
            AnsiConsole.Write(chart);
            AnsiConsole.MarkupLineInterpolated($"{"Total",7} {fastestTotalMs,11:0.000} ms or {MultipleToString(slowestTotalMs, fastestTotalMs)} faster then slowest");

            var expectedMs = 250.0 * byFastestTime.Count;
            AnsiConsole.MarkupLineInterpolated($"{"Expect",7} {expectedMs,9:0.0} a difference of {fastestTotalMs - expectedMs:0.0}ms");
        }

        var yearGroups = byFastestTime.Select(o => o.Item)
            .GroupBy(o => o.Year)
            .OrderBy(g => g.Key)
            .Select(g => new
            {
                Year = g.Key,
                AverageDuration = g.Sum(o => o.ElapsedMs) / g.Count()
            })
            .ToList();

        if (yearGroups.Count > 1)
        {
            var yearBreakdownChart = new BarChart().Width(60).Label("Year Avg. Duration (Log Diff)");
            var minDuration = yearGroups.Min(o => Math.Log10(o.AverageDuration));
            var maxDuration = yearGroups.Max(o => Math.Log10(o.AverageDuration));
            var deltaDuration = maxDuration - minDuration;

            foreach (var yearGroup in yearGroups)
            {
                var diff = Math.Log10(yearGroup.AverageDuration) - minDuration;
                var color = GetColor(1.0 - diff / deltaDuration);
                yearBreakdownChart.AddItem($"{yearGroup.Year,6}", diff, color);
            }

            AnsiConsole.Write(yearBreakdownChart);
        }

        var possibleYears = possible.Select(o => o.Year).Distinct().OrderBy(x => x).ToList();
        var yearChart = new BarChart().Width(60).Label("Year Completion");

        void AddChartLine(BarChart chart, string label, int completed, int expected)
        {
            var color = GetColor(1.0 * completed / expected);

            chart.AddItem(
                $"[bold]{label,6}[/] {completed,3} of {expected,3}",
                100.0 * completed / expected,
                color);
        }

        foreach (var year in possibleYears)
        {
            var completed = byFastestTime.Count(o => o.Item.Year == year);
            var yearExpected = possible.Count(o => o.Year == year);
            AddChartLine(yearChart, year.ToString(), completed, yearExpected);

        }
        AddChartLine(yearChart, "Total", byFastestTime.Count, possible.Count());

        AnsiConsole.Write(yearChart);

        var dayGroups = byFastestTime.Select(o => o.Item)
            .GroupBy(o => o.Day)
            .OrderBy(g => g.Key)
            .Select(g => new
            {
                Day = g.Key,
                Count = g.Count(),
                AverageDuration = g.Sum(o => o.ElapsedMs) / g.Count()
            })
            .ToList();

        if (dayGroups.Count > 1)
        {
            var dayBreakdownChart = new BarChart().Width(60).Label("Day Avg. Duration (Log Diff)");
            var minDuration = dayGroups.Min(o => Math.Log10(o.AverageDuration));
            var maxDuration = dayGroups.Max(o => Math.Log10(o.AverageDuration));
            var deltaDuration = maxDuration - minDuration;

            foreach (var dayGroup in dayGroups)
            {
                var diff = Math.Log10(dayGroup.AverageDuration) - minDuration;
                var color = GetColor(1.0 - diff / deltaDuration);
                dayBreakdownChart.AddItem($"{dayGroup.Day,6}", diff, color);
            }

            AnsiConsole.Write(dayBreakdownChart);
        }

        var possibleDays = possible.Select(o => o.Day).Distinct().OrderBy(x => x).ToList();
        var dayChart = new BarChart().Width(60).Label("Day Completion");
        foreach (var day in possibleDays)
        {
            var completed = byFastestTime.Where(o => o.Item.Day == day).Count();
            var dayExpected = possible.Where(o => o.Day == day).Count();
            AddChartLine(dayChart, day.ToString(), completed, dayExpected);

        }
        AddChartLine(dayChart, "Total", byFastestTime.Count, possible.Count());

        AnsiConsole.Write(dayChart);

        return 0;
    }

    internal static async Task<int> ResetCommand(Solution[] solutions)
    {
        if (NorthPole == null)
        {
            throw new InvalidOperationException("NorthPole is not initialized.");
        }

        var uniqueYearDays = solutions.Select(d => (d.Year, d.Day)).Distinct();

        foreach (var solution in uniqueYearDays)
        {
            var (year, day) = solution;
            await NorthPole.ResetAsync(year, day);
        }

        return 0;
    }

    public static async Task<int> RunAsync(IEnumerable<Solution> days)
    {
        try
        {
            RootCommand rootCommand = CreateRootCommand(days);

            var args = Environment.GetCommandLineArgs().Skip(1).ToArray();

            var parseResult = rootCommand.Parse(args);

            return await parseResult.InvokeAsync(new InvocationConfiguration
            {
                EnableDefaultExceptionHandler = false
            });
        }
        catch (InvalidSessionFileException ex)
        {
            Console.Error.WriteLine("\nPlease visit http://adventofcode.com and login to create a session cookie.");
            Console.Error.WriteLine($"Then save the cookie to a file named '{ex.Message}' in this directory.");

            return 1;
        }
    }

    private static RootCommand CreateRootCommand(IEnumerable<Solution> days)
    {
        NorthPole = NorthPoleBuilder.CreateNorthPole();

        days = days.Concat(ExternalSolutionDiscovery.Discover(NorthPole.Options)).ToArray();

        var minYear = days.Min(d => d.Year);
        var maxYear = days.Max(d => d.Year);
        var minDay = days.Min(d => d.Day);
        var maxDay = days.Max(d => d.Day);

        var solutionParser = new SolutionParser(days, NorthPole);

        Argument<Solution[]> solutionsArgument = new("year:day")
        {
            Description = $"The year ({minYear}-{maxYear}) and/or the day ({minDay}-{maxDay}) to run",
            DefaultValueFactory = results => solutionParser.ParseArguments(results, true),
            CustomParser = results => solutionParser.ParseArguments(results, true),
            Arity = ArgumentArity.ZeroOrMore
        };

        Option<InputType> inputTypeOption = new("--inputType", "-i")
        {
            DefaultValueFactory = _ => InputType.Official
        };

        Command runCommand = new("run", "Run the specified day's solution")
        {
            solutionsArgument,
            inputTypeOption
        };

        runCommand.SetAction((parseResult, ct) => RunCommand(
            parseResult.GetRequiredValue(solutionsArgument),
            parseResult.GetValue(inputTypeOption),
            ct));

        Argument<Solution[]> multipleSolutionsArgument = new("year:day")
        {
            Description = $"The year ({minYear}-{maxYear}) and/or the day ({minDay}-{maxDay}) to run",
            DefaultValueFactory = results => solutionParser.ParseArguments(results, false),
            CustomParser = results => solutionParser.ParseArguments(results, false),
            Arity = ArgumentArity.ZeroOrMore
        };

        Option<int> repeatsOption = new Option<int>("--repeats", "-r")
        {
            Description = "The number of times to repeat each solution for benchmarking purposes",
            DefaultValueFactory = _ => 1
        };

        Option<bool> fastestOption = new Option<bool>("--fastest", "-f")
        {
            Description = "Only show the fastest solution for each day"
        };

        Option<bool> completeOption = new Option<bool>("--complete", "-c")
        {
            Description = "Only show days with all solutions correct"
        };

        Command testCommand = new("test", "Test and benchmark solutions")
        {
            multipleSolutionsArgument,
            repeatsOption,
            fastestOption,
            completeOption
        };

        SolutionParser possiblesParser = new(NorthPole.AllPossibleDates(), NorthPole);

        testCommand.SetAction((parseResult, ct) =>
        {
            var solutionsResult = parseResult.GetResult(multipleSolutionsArgument) ?? throw new InvalidOperationException("No solutions parsed");
            var possibles = possiblesParser.ParseArguments(solutionsResult, false);

            return TestCommand(
               parseResult.GetRequiredValue(multipleSolutionsArgument),
               possibles,
               parseResult.GetValue(repeatsOption),
               parseResult.GetValue(fastestOption),
               parseResult.GetValue(completeOption),
               ct);
        });

        Command benchCommand = new("bench", "Benchmark solutions")
        {
            multipleSolutionsArgument
        };

        benchCommand.SetAction(parseResult =>
        {
            var solutionsResult = parseResult.GetResult(multipleSolutionsArgument) ?? throw new InvalidOperationException("No solutions parsed");
            return BenchCommand(
                parseResult.GetRequiredValue(multipleSolutionsArgument),
                parseResult.UnmatchedTokens.ToArray());
        });

        Command resetCommand = new("reset", "Reset the input for a specific day")
        {
            solutionsArgument
        };

        resetCommand.SetAction((parseResult, ct) =>
            ResetCommand(parseResult.GetRequiredValue(solutionsArgument)));

        RootCommand rootCommand = new("Advent of Code CLI")
        {
            Subcommands = { runCommand, testCommand, benchCommand, resetCommand },
        };

        return rootCommand;
    }

    private static Color GetColor(double amount)
    {
        return ColorUtil.HslToRgb(amount * 120, 100.0, 50.0);
    }
}
