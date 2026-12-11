namespace AdventOfCode.Cli;

/// <summary>
/// Decodes the small "ASCII art" letters some puzzles display (six rows, '#' lit, '.' or ' ' dark)
/// so that a rendered answer can be compared with the letters the site expects.
/// </summary>
public static class AsciiArtOcr
{
    private const int Rows = 6;
    private const int Pitch = 5;

    // Glyph rows joined by '/', lit pixels as '#', trimmed to their own width.
    private static readonly Dictionary<string, char> Glyphs = new()
    {
        [".##./#..#/#..#/####/#..#/#..#"] = 'A',
        ["###./#..#/###./#..#/#..#/###."] = 'B',
        [".##./#..#/#.../#.../#..#/.##."] = 'C',
        ["####/#.../###./#.../#.../####"] = 'E',
        ["####/#.../###./#.../#.../#..."] = 'F',
        [".##./#..#/#.../#.##/#..#/.###"] = 'G',
        ["#..#/#..#/####/#..#/#..#/#..#"] = 'H',
        [".###/..#./..#./..#./..#./.###"] = 'I',
        ["..##/...#/...#/...#/#..#/.##."] = 'J',
        ["#..#/#.#./##../#.#./#.#./#..#"] = 'K',
        ["#.../#.../#.../#.../#.../####"] = 'L',
        [".##./#..#/#..#/#..#/#..#/.##."] = 'O',
        ["###./#..#/#..#/###./#.../#..."] = 'P',
        ["###./#..#/#..#/###./#.#./#..#"] = 'R',
        [".###/#.../#.../.##./...#/###."] = 'S',
        ["#..#/#..#/#..#/#..#/#..#/.##."] = 'U',
        ["#...#/#...#/.#.#./..#../..#../..#.."] = 'Y',
        ["####/...#/..#./.#../#.../####"] = 'Z',
    };

    /// <summary>Returns the letters, or null if the text is not a grid of recognised glyphs.</summary>
    public static string? TryDecode(string? text)
    {
        if (string.IsNullOrWhiteSpace(text))
        {
            return null;
        }

        var lines = text.Split('\n').Select(l => l.TrimEnd('\r')).ToList();
        while (lines.Count > 0 && lines[^1].Trim().Length == 0) lines.RemoveAt(lines.Count - 1);
        while (lines.Count > 0 && lines[0].Trim().Length == 0) lines.RemoveAt(0);

        if (lines.Count != Rows || lines.Any(l => l.Any(c => c is not ('#' or '█' or '.' or ' '))))
        {
            return null;
        }

        var width = lines.Max(l => l.Length);
        var grid = lines.Select(l => l.PadRight(width).Select(c => c is '#' or '█').ToArray()).ToArray();

        // Letters sit on a fixed five column pitch; most are four wide, but a few (Y) fill the cell.
        var result = new System.Text.StringBuilder();
        for (var start = 0; start < width; start += Pitch)
        {
            var end = Math.Min(start + Pitch, width);
            while (end > start && !grid.Any(r => r[end - 1])) end--;

            if (end == start)
            {
                continue;
            }

            var key = string.Join('/', grid.Select(r =>
                new string(r.Skip(start).Take(end - start).Select(p => p ? '#' : '.').ToArray())));

            if (!Glyphs.TryGetValue(key, out var letter))
            {
                return null;
            }

            result.Append(letter);
        }

        return result.Length > 0 ? result.ToString() : null;
    }
}
