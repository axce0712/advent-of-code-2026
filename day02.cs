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
    public static int Travel(string program)
    {
        var waypoints = new Waypoints();
        var totalDistance = 0;
        foreach (var target in program)
        {
            totalDistance += waypoints.AdvanceTo(target);
        }

        return totalDistance;
    }

    public static int TravelFurthest(string program)
    {
        var waypoints = new Waypoints();
        var p = new RobotProgram(program);
        var instructions = new HashSet<char>(program);
        var totalDistance = 0;
        while (instructions.Count > 0)
        {
            var furthest = waypoints.FurthestDistance(instructions);
            totalDistance += waypoints.AdvanceTo(furthest);
            if (p.TryRelease(furthest))
            {
                instructions.Remove(furthest);
            }
        }

        return totalDistance;
    }
}

internal sealed class Waypoints()
{
    private const string Pattern = "roygbv";
    private int _index = 0;

    public int AdvanceTo(char waypoint)
    {
        var distance = Distance(waypoint);
        _index = (_index + distance) % Pattern.Length;
        return distance;
    }

    private int Distance(char waypoint)
    {
        var index = _index;
        var distance = 0;
        do
        {
            index = (index + 1) % Pattern.Length;
            distance++;
        } while (Pattern[index] != waypoint);

        return distance;
    }

    internal char FurthestDistance(IReadOnlySet<char> instructions)
    {
        return instructions.MaxBy(Distance);
    }
}

internal ref struct RobotProgram
{
    private readonly Dictionary<char, int> _instructionCounts;

    public RobotProgram(string pattern)
    {
        ArgumentOutOfRangeException.ThrowIfZero(pattern.Length);
        _instructionCounts = pattern.CountBy(x => x).ToDictionary();
    }

    public bool TryRelease(char instruction)
    {
        return --_instructionCounts[instruction] == 0;
    }
}
