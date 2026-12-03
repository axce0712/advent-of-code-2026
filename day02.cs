// Console.WriteLine(Robot.Travel("obbvb"));
// Console.WriteLine(Robot.Travel("roygbv"));
// Console.WriteLine(Robot.Travel("vbgyor"));
// Console.WriteLine(Robot.Travel("vvvvvv"));
Console.WriteLine(Robot.Travel(File.ReadAllText("inputs/day02.txt")));

// Console.WriteLine(Robot.TravelFurthest("rybryb"));
// Console.WriteLine(Robot.TravelFurthest("vrvbvg"));
// Console.WriteLine(Robot.TravelFurthest("groovyyoyo"));
// Console.WriteLine(Robot.TravelFurthest("roygbvroygbvroygbv"));
Console.WriteLine(Robot.TravelFurthest(File.ReadAllText("inputs/day02.txt")));

internal static class Robot
{
    private const string Pattern = "roygbv";

    public static int Travel(string program)
    {
        var index = 0;
        var totalDistance = 0;
        foreach (var c in program)
        {
            var target = Pattern.IndexOf(c);
            totalDistance += ((target - index + Pattern.Length - 1) % Pattern.Length) + 1;
            index = target;
        }

        return totalDistance;
    }

    public static int TravelFurthest(string program)
    {
        Span<int> counts = stackalloc int[Pattern.Length];
        foreach (var c in program)
        {
            counts[Pattern.IndexOf(c)]++;
        }

        var index = 0;
        var total = 0;
        while (true)
        {
            var furthest = 0;
            for (var distance = Pattern.Length; distance >= 1; distance--)
            {
                if (counts[(index + distance) % Pattern.Length] > 0)
                {
                    furthest = distance;
                    break;
                }
            }

            if (furthest == 0)
            {
                return total;
            }

            index = (index + furthest) % Pattern.Length;
            counts[index]--;
            total += furthest;
        }
    }
}
