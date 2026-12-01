using System.Numerics;

var ids = File.ReadLines("inputs/day01.txt")
    .Select(long.Parse)
    .CountBy(x => x)
    .OrderBy(x => x.Value)
    .ThenBy(x => x.Key)
    .Select(kvp => kvp.Key)
    .ToList();

Console.WriteLine(ids.TakeLast(3).Product());
Console.WriteLine(ids.Take(3).Product());

internal static class Extensions
{
    public static T Product<T>(this IEnumerable<T> xs)
        where T : IMultiplyOperators<T, T, T>, IMultiplicativeIdentity<T, T> =>
        xs.Aggregate(T.MultiplicativeIdentity, (a, x) => a * x);
}
