using Raven.CodeAnalysis.CodeGen;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class SequencePointRangeTests
{
    [Fact]
    public void OutOfOrderRangesAllowTouchingEndpointsAndRejectOverlapsWithinOneDocument()
    {
        List<SequencePointRange> points = [];
        void Insert(SequencePointRange point, int expected)
        {
            var index = point.FindInsertionIndex(points);
            Assert.Equal(expected, index);
            if (index >= 0)
                points.Insert(index, point);
        }

        Insert(new("a", 3, 5, 4, 2), 0);
        Insert(new("a", 1, 1, 2, 1), 0);
        Insert(new("a", 2, 1, 3, 5), 1);
        Insert(new("a", 4, 2, 4, 3), 3);
        Insert(new("a", 2, 1, 3, 5), -1);
        Insert(new("a", 3, 4, 3, 6), -1);
        Insert(new("a", 1, 1, 5, 1), -1);
        Insert(new("a", 2, 2, 2, 4), -1);
        Insert(new("b", 1, 1, 5, 1), 4);
        Insert(new("A", 1, 1, 5, 1), 0);
    }
}
