using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Security.Cryptography;

namespace Raven.CodeAnalysis;

internal sealed class MsBuildProjectEvaluationCache(
    RavenProjectConventions conventions,
    ProjectSystemPerformanceInstrumentation instrumentation)
{
    private readonly Dictionary<Key, Entry> _entries = [];
    private readonly object _gate = new();

    internal void Clear()
    {
        lock (_gate)
            _entries.Clear();
    }

    internal MsBuildProjectEvaluationResult Evaluate(
        string projectFilePath,
        string? requestedTargetFramework,
        string? requestedConfiguration)
    {
        var key = Key.Create(
            projectFilePath,
            requestedTargetFramework,
            requestedConfiguration);
        instrumentation.RecordEvaluationRequest();

        lock (_gate)
        {
            if (_entries.TryGetValue(key, out var cached))
            {
                if (cached.IsCurrent())
                {
                    instrumentation.RecordEvaluationCacheHit();
                    return cached.Evaluation;
                }

                _entries.Remove(key);
                instrumentation.RecordEvaluationCacheInvalidation();
            }

            var started = Stopwatch.GetTimestamp();
            try
            {
                var evaluation = MsBuildProjectEvaluator.Evaluate(
                    key.ProjectFilePath,
                    conventions,
                    requestedTargetFramework,
                    requestedConfiguration);
                CacheEvaluation(key, evaluation);
                return evaluation;
            }
            catch
            {
                instrumentation.RecordEvaluationFailure();
                throw;
            }
            finally
            {
                instrumentation.RecordEvaluation(Stopwatch.GetTimestamp() - started);
            }
        }
    }

    internal void Seed(
        string projectFilePath,
        string? requestedTargetFramework,
        string? requestedConfiguration,
        MsBuildProjectEvaluationResult evaluation)
    {
        var key = Key.Create(
            projectFilePath,
            requestedTargetFramework,
            requestedConfiguration);
        lock (_gate)
            CacheEvaluation(key, evaluation);
    }

    private void CacheEvaluation(Key key, MsBuildProjectEvaluationResult evaluation)
        => _entries[key] = new Entry(evaluation);

    private readonly record struct Key(
        string ProjectFilePath,
        string? TargetFramework,
        string? Configuration)
    {
        public static Key Create(
            string projectFilePath,
            string? targetFramework,
            string? configuration)
            => new(
                Path.GetFullPath(projectFilePath),
                Normalize(targetFramework),
                Normalize(configuration));

        private static string? Normalize(string? value)
            => string.IsNullOrWhiteSpace(value) ? null : value.Trim().ToUpperInvariant();
    }

    private sealed class Entry(MsBuildProjectEvaluationResult evaluation)
    {
        private readonly FileStamp[] _inputs = evaluation.EvaluationInputPaths.Select(FileStamp.Create).ToArray();

        internal MsBuildProjectEvaluationResult Evaluation { get; } = evaluation;

        internal bool IsCurrent()
        {
            foreach (var input in _inputs)
            {
                if (!input.IsCurrent())
                    return false;
            }

            return true;
        }
    }

    private readonly struct FileStamp(string path, byte[]? contentHash)
    {
        internal static FileStamp Create(string path) => new(path, ComputeContentHash(path));

        internal bool IsCurrent() => contentHash.AsSpan().SequenceEqual(ComputeContentHash(path));

        private static byte[]? ComputeContentHash(string path)
        {
            if (!File.Exists(path))
                return null;

            using var stream = File.OpenRead(path);
            return SHA256.HashData(stream);
        }
    }
}
