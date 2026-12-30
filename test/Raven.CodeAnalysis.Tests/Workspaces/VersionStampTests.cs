using System.Reflection;
using System.Text.RegularExpressions;
using System.Threading.Tasks;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public class VersionStampTests
{
    private static readonly Regex DebugLocalRx = new(@"local=(\d+)", RegexOptions.Compiled);
    private static readonly Regex DebugGlobalRx = new(@"global=(\d+)", RegexOptions.Compiled);

    private static int GetLocal(VersionStamp s)
    {
        var m = DebugLocalRx.Match(s.ToDebugString());
        return m.Success ? int.Parse(m.Groups[1].Value) : throw new InvalidOperationException("local not found");
    }

    private static int GetGlobal(VersionStamp s)
    {
        var m = DebugGlobalRx.Match(s.ToDebugString());
        return m.Success ? int.Parse(m.Groups[1].Value) : throw new InvalidOperationException("global not found");
    }

    private static VersionStamp CreateStamp(DateTime time, int local, int global)
    {
        var ctor = typeof(VersionStamp).GetConstructor(
            BindingFlags.NonPublic | BindingFlags.Instance, null,
            [typeof(DateTime), typeof(int), typeof(int)], null);
        Assert.NotNull(ctor);
        return (VersionStamp)ctor!.Invoke([time, local, global]);
    }

    [Fact]
    public void FullTimestampParticipatesInOrdering()
    {
        var boundary = new DateTime(1L << 48, DateTimeKind.Utc);
        var before = CreateStamp(boundary.AddTicks(-1), 0, 5);
        var after = CreateStamp(boundary, 0, 5);
        Assert.True(before < after);
        Assert.True(after.CompareTo(before) > 0);
        Assert.NotEqual(CreateStamp(DateTime.UnixEpoch, 0, 5),
            CreateStamp(DateTime.UnixEpoch.AddTicks(1L << 48), 0, 5));
    }

    [Fact]
    public void DisplayPreservesAllParts()
    {
        var time = DateTime.UnixEpoch;
        var stamp = CreateStamp(time, 3, 65);
        var value = new UInt128((ulong)time.Ticks, (3UL << 32) | 65);
        Assert.Equal(value.ToString(), stamp.ToString());
        Assert.Equal($"0x{value:X16} (utc={time:O}, local=3, global=65)", stamp.ToDebugString());
    }

    [Fact]
    public void GlobalTagsDoNotAliasAfterSixtyFourCreations()
    {
        var first = CreateStamp(DateTime.UnixEpoch, 0, 1);
        var copy = CreateStamp(DateTime.UnixEpoch, 0, 1);
        var later = CreateStamp(DateTime.UnixEpoch, 0, 65);
        Assert.True(first == copy);
        Assert.Equal(first.GetHashCode(), copy.GetHashCode());
        Assert.True(first != later);
        Assert.True(first < later);
        Assert.NotEqual(first.ToString(), later.ToString());
    }

    [Fact]
    public void GetNewerVersion_InSameTick_IncrementsLocal()
    {
        var s1 = CreateStamp(DateTime.UtcNow.AddMinutes(1), 0, 5);
        var s2 = s1.GetNewerVersion();

        Assert.True(s2 > s1);
        Assert.Equal(GetLocal(s1) + 1, GetLocal(s2));
    }

    [Fact]
    public async Task GetNewerVersion_AfterTick_ResetsLocalToZero()
    {
        var s1 = VersionStamp.Create();
        // ensure the clock advances to a later tick
        await Task.Delay(2);

        var s2 = s1.GetNewerVersion();

        Assert.True(s2 > s1);
        Assert.Equal(0, GetLocal(s2));
    }

    [Fact]
    public void GetNewerVersion_ReusesGlobalTag()
    {
        var s1 = VersionStamp.Create();
        var g1 = GetGlobal(s1);

        // Get a few newer versions; global should stay identical
        var s2 = s1.GetNewerVersion();
        var s3 = s2.GetNewerVersion();

        Assert.Equal(g1, GetGlobal(s2));
        Assert.Equal(g1, GetGlobal(s3));
    }

    [Fact]
    public async Task Sequence_IsStrictlyMonotonic()
    {
        var s = VersionStamp.Create();

        for (int i = 0; i < 2000; i++)
        {
            var newer = s.GetNewerVersion();
            Assert.True(newer > s, $"Not strictly increasing at i={i}");
            s = newer;

            // Occasionally sleep so we exercise both same-tick (local++) and next-tick (local=0) paths
            if (i % 100 == 0) await Task.Delay(1);
        }
    }

    [Fact]
    public void LocalOverflow_AdvancesLogicalTickWithoutWaitingForClock()
    {
        var time = DateTime.UtcNow.AddHours(1);
        var stamp = CreateStamp(time, 1023, 5);
        var next = stamp.GetNewerVersion();
        Assert.True(next > stamp);
        Assert.Equal(CreateStamp(time.AddTicks(1), 0, 5), next);
        Assert.Equal(0, GetLocal(next));
    }

    [Fact]
    public void ConcurrentCreationProducesDistinctStamps()
    {
        var stamps = new VersionStamp[4096];
        Parallel.For(0, stamps.Length, i => stamps[i] = VersionStamp.Create());
        Assert.Equal(stamps.Length, stamps.Distinct().Count());
        Assert.All(stamps, stamp => Assert.True(stamp > default(VersionStamp)));
    }

    [Fact]
    public void CreateAdvancesInCallOrder()
    {
        var previous = VersionStamp.Create();
        for (var i = 0; i < 2048; i++)
        {
            var next = VersionStamp.Create();
            Assert.True(previous < next);
            previous = next;
        }
    }
}
