using System;
using System.Collections.Generic;

namespace Raven.CodeAnalysis.Diagnostics;

public static class BuiltInAnalyzers
{
    // Keep enableSuggestions for callers. Optional analyzers use the project configuration.
    public static Project AddBuiltInAnalyzers(this Project project, bool enableSuggestions = false)
    {
        var registration = new Registration(project);
        registration.Add<MissingReturnTypeAnnotationAnalyzer>("typing");
        registration.Add<EventDelegateMustBeNullableAnalyzer>();
        registration.Add<VarCanBeLetAnalyzer>("typing");
        registration.Add<NonNullDeclarationsAnalyzer>("typing");
        registration.Add<PreferIsNullOverEqualityAnalyzer>();

        registration.Add<UninitializedPropertyAnalyzer>();
        registration.Add<UninitializedFieldAnalyzer>();

        registration.Add<ImmutableCollectionOperationResultAnalyzer>();

        registration.Add<UnusedPropertyAnalyzer>("usage");
        registration.Add<UnusedMethodAnalyzer>("usage");
        registration.Add<UnusedLocalAnalyzer>();
        registration.Add<UnusedParameterAnalyzer>("usage");
        registration.Add<UnusedImportDirectiveAnalyzer>();
        registration.Add<DisposableObjectAnalyzer>();
        registration.Add<UnusedExpressionResultAnalyzer>();
        registration.Add<UnawaitedTaskAnalyzer>();

        registration.Add<UnsafeUnwrapAnalyzer>();
        registration.Add<ThrowStatementUseResultAnalyzer>("errorhandling");
        registration.Add<PreferDuLinqExtensionsAnalyzer>("errorhandling");

        registration.Add<MemberCanBePrivateAnalyzer>("design");
        registration.Add<MemberCanBeStaticAnalyzer>("design");

        return registration.Current;
    }

    private sealed class Registration(Project project)
    {
        private HashSet<Type>? _registered;

        internal Project Current { get; private set; } = project;

        internal void Add<TAnalyzer>(string? category = null) where TAnalyzer : DiagnosticAnalyzer, new()
        {
            var options = Current.CompilationOptions;
            var type = typeof(TAnalyzer);
            if (category is not null && (options is null ||
                !AnalyzerOptionUtilities.IsAnalyzerEnabled(type, options.EnabledAnalyzers, category)))
                return;

            if (options is not null && AnalyzerOptionUtilities.IsAnalyzerDisabled(type, options.DisabledAnalyzers))
                return;

            // Built-in analyzers are sealed. Resolve existing factories only once per registration pass.
            if (_registered is null)
            {
                _registered = [];
                foreach (var reference in Current.AnalyzerReferences)
                    foreach (var analyzer in reference.GetAnalyzers())
                        _registered.Add(analyzer.GetType());
            }

            if (_registered.Add(type))
                Current = Current.AddAnalyzerReference(new AnalyzerReference(new TAnalyzer()));
        }
    }
}
