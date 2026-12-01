#pragma warning disable CS0219 // Variable is assigned but its value is never used

var sample = """
    57
    57
    55
    57
    76
    78
    57
    45
    43
    78
    43
    76
    43
    78
    57
    45
    57
    76
    43
    43
    76
    """;

// var ids = sample.Split("\n").Select(int.Parse).ToList();
var ids = File.ReadLines("inputs/day01.txt").Select(int.Parse).ToList();
Console.WriteLine(PartOne(ids));
Console.WriteLine(PartTwo(ids));
return;

static int Solve(IEnumerable<int> ids, IComparer<int> comparer) =>
    ids.CountBy(x => x)
        .OrderBy(kvp => kvp.Value, comparer)
        .Take(3)
        .Aggregate(1, (acc, kvp) => acc * kvp.Key);

static int PartOne(IEnumerable<int> ids) =>
    Solve(ids, Comparer<int>.Create((a, b) => b.CompareTo(a)));

static int PartTwo(IEnumerable<int> ids) => Solve(ids, Comparer<int>.Default);
