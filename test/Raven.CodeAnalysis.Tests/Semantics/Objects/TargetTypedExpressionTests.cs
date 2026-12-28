using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class TargetTypedExpressionTests : DiagnosticTestBase
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("Item(.A)")]
    [InlineData("Item(.A, .B)")]
    [InlineData("Item(values: .A)")]
    [InlineData("Item((.A))")]
    [InlineData("Take(.A)")]
    [InlineData("Take(values: .A)")]
    [InlineData("Take((.A))")]
    [InlineData("Take([.A, .B])")]
    [InlineData("Pack(.A)")]
    [InlineData("Pack([.A, .B])")]
    [InlineData("Value.A == (.A)")]
    [InlineData("((.B)) != Value.A")]
    public void DotNet_ContextFlowsToLeadingDotMembers(string expression)
    {
        var source = $$"""
            enum Value { A, B }

            class Item {
                init(values: Value ...) {}
            }

            class Probe {
                static func Take(values: Value ...) -> int => 0
                static func Pack(params values: Value[]) -> int => 0

                static func Run() -> unit {
                    let result = {{expression}}
                }
            }
            """;
        CreateVerifier(source).Verify();
    }

    [Fact]
    public void TargetTypedMemberAccess_UsesParameterType()
    {
        string testCode = """
class Bar {
    init() {}
    static val Instance: Bar {
        get { return Bar() }
    }
}

class Program {
    static func Consume(x: Bar) -> unit {}
    static func Run() -> unit {
        Consume(.Instance)
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedMethodBinding_UsesAssignmentType()
    {
        string testCode = """
class Program {
    static func Run() -> unit {
        let number: int = .Parse("42")
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedMethodBinding_UsesAssignmentStatementType()
    {
        string testCode = """
enum Color { Red, Blue }

class Program {
    static func Run() -> unit {
        var color: Color = .Red
        color = .Blue
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedMemberAccess_ParticipatesInOverloadResolution()
    {
        string testCode = """
import System.*
import System.Reflection.*

class Program {
    static func Run() -> unit {
        let members = typeof(System.Object).GetMembers(.NonPublic)
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedMemberBinding_AllowsBinaryOperators()
    {
        string testCode = """
import System.Reflection.*

class Program {
    static func Use(flags: BindingFlags) -> unit {}

    static func Run() -> unit {
        let flags: BindingFlags = .NonPublic | .Static
        Use(.Public & .Static)
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedMemberBinding_UsesConstructorParameterType()
    {
        string testCode = """
enum Value { A, B }

class Item {
    init(value: Value) {}
}

class Program {
    static func Run() -> unit {
        let item = Item(.A)
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedConstructorBinding_UsesAssignmentType()
    {
        string testCode = """
class Point {
    init(x: int, y: int) {}
}

class Program {
    static func Run() -> unit {
        let point: Point = .(2, -1)
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedConstructorBinding_UsesConstructorParameterType()
    {
        string testCode = """
class Point {
    init(x: int, y: int) {}
}

class Segment {
    init(start: Point, end: Point) {}
}

class Program {
    static func Run() -> unit {
        let segment = Segment(.(0, 0), .(2, -1))
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedConstructorBinding_UsesCollectionElementType()
    {
        string testCode = """
import System.Collections.Generic.*

union UserStatus {
    case Active
    case Suspended(reason: string)
}

class User {
    init(id: int, name: string, title: string, status: UserStatus) {}
}

class Program {
    static func Run() -> unit {
        let users: List<User> = [
            .(1, "Ada", "compiler engineer", .Active),
            .(2, "Bo", "member", .Suspended("email bounced"))
        ]
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedMemberBinding_BindsStaticProperty_ForReferenceTypeParameter()
    {
        string testCode = """
import System.Text.*

class Program {
    static func Use(value: Encoding) -> unit {}

    static func Run() -> unit {
        Use(.UTF8)
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }

    [Fact]
    public void TargetTypedMemberBinding_BindsStaticProperty_ForNullableReferenceTypeParameter()
    {
        string testCode = """
import System.Text.*

class Program {
    static func Use(value: Encoding?) -> unit {}

    static func Run() -> unit {
        Use(.UTF8)
    }
}
""";
        var verifier = CreateVerifier(testCode);
        verifier.Verify();
    }
}
