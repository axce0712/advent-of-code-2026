var ids = File.ReadLines("inputs/day01.txt")
    .Select(long.Parse)
    .CountBy(x => x)
    .OrderBy(x => x.Value)
    .ThenBy(x => x.Key)
    .Select(kvp => kvp.Key)
    .ToList();

Console.WriteLine(Product(ids.TakeLast(3)));
Console.WriteLine(Product(ids.Take(3)));
return;

static long Product(IEnumerable<long> xs) => xs.Aggregate(1L, (a, x) => a * x);
