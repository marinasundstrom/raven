namespace Raven.CodeAnalysis;

/// <summary>An immutable, ordered version token for a workspace item.</summary>
public readonly record struct VersionStamp : IComparable<VersionStamp>
{
    private readonly DateTime _utcLastModified;
    private readonly int _localIncrement;
    private readonly int _globalIncrement;

    private static int s_globalVersion = 1000;
    private static long s_lastCreatedTicks;

    private VersionStamp(DateTime utcLastModified, int localIncrement, int globalIncrement)
    {
        if (utcLastModified != default && utcLastModified.Kind != DateTimeKind.Utc)
            throw new ArgumentException("Timestamp must be expressed in UTC", nameof(utcLastModified));

        _utcLastModified = utcLastModified;
        _localIncrement = localIncrement;
        _globalIncrement = globalIncrement;
    }

    /// <summary>Creates a monotonically increasing stamp within the current process.</summary>
    public static VersionStamp Create()
    {
        var now = DateTime.UtcNow.Ticks;
        while (true)
        {
            var previous = Volatile.Read(ref s_lastCreatedTicks);
            var next = Math.Max(now, previous + 1);
            if (Interlocked.CompareExchange(ref s_lastCreatedTicks, next, previous) == previous)
                return new VersionStamp(new DateTime(next, DateTimeKind.Utc), 0, Interlocked.Increment(ref s_globalVersion));
        }
    }

    /// <summary>Advances the version of the same workspace item.</summary>
    public VersionStamp GetNewerVersion()
    {
        var now = DateTime.UtcNow;
        if (now > _utcLastModified)
            return new VersionStamp(now, 0, _globalIncrement);
        if (_localIncrement < 1023)
            return new VersionStamp(_utcLastModified, _localIncrement + 1, _globalIncrement);

        // Advance the logical clock even if the system clock has moved backwards.
        return new VersionStamp(_utcLastModified.AddTicks(1), 0, _globalIncrement);
    }

    public int CompareTo(VersionStamp other)
    {
        var time = _utcLastModified.CompareTo(other._utcLastModified);
        if (time != 0)
            return time;
        var local = _localIncrement.CompareTo(other._localIncrement);
        if (local != 0)
            return local;
        return _globalIncrement.CompareTo(other._globalIncrement);
    }

    public static bool operator >(VersionStamp left, VersionStamp right) => left.CompareTo(right) > 0;
    public static bool operator <(VersionStamp left, VersionStamp right) => left.CompareTo(right) < 0;

    private UInt128 DisplayValue =>
        new((ulong)_utcLastModified.Ticks, ((ulong)_localIncrement << 32) | unchecked((uint)_globalIncrement));

    public override string ToString() => DisplayValue.ToString();

    public string ToDebugString() =>
        $"0x{DisplayValue:X16} (utc={_utcLastModified:O}, local={_localIncrement}, global={_globalIncrement})";
}
