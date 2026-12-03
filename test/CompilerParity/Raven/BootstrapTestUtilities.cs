extern alias Seed;

// Reference-pack discovery is test setup. TargetFrameworkResolver is not ported
// yet; the target/runtime implementations exercised by these tests remain Raven's.
global using TargetFrameworkResolver = Seed::Raven.CodeAnalysis.TargetFrameworkResolver;
