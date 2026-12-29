using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>
/// Provides solution and project persistence for workspaces.
/// </summary>
public class PersistenceService
{
    public virtual ProjectId OpenProject(Workspace workspace, string projectFilePath)
    {
        if (workspace.Services.ProjectSystemService is { } projectSystemService)
            return projectSystemService.OpenProject(workspace, projectFilePath);

        throw new NotSupportedException("Project persistence requires a project-system service.");
    }

    public virtual void SaveProject(Project project, string filePath)
    {
        if (project.Solution.Services.ProjectSystemService is { } projectSystemService)
        {
            projectSystemService.SaveProject(project, filePath);
            return;
        }

        throw new NotSupportedException("Project persistence requires a project-system service.");
    }

    /// <summary>
    /// Enables file system watching for project documents. Caller is responsible
    /// for disposing the returned handle to stop watching.
    /// </summary>
    public virtual IDisposable EnableFileWatching(RavenWorkspace workspace)
    {
        if (workspace is null) throw new ArgumentNullException(nameof(workspace));
        return new FileWatcher(workspace);
    }

    private sealed class FileWatcher : IDisposable
    {
        private readonly RavenWorkspace _workspace;
        private readonly Dictionary<ProjectId, FileSystemWatcher> _watchers = new();

        public FileWatcher(RavenWorkspace workspace)
        {
            _workspace = workspace;
            foreach (var project in workspace.CurrentSolution.Projects)
                WatchProject(project);
            _workspace.WorkspaceChanged += OnWorkspaceChanged;
        }

        private void WatchProject(Project project)
        {
            if (string.IsNullOrEmpty(project.FilePath))
                return;

            var id = project.Id;
            var watcher = new FileSystemWatcher(Path.GetDirectoryName(Path.GetFullPath(project.FilePath))!)
            {
                NotifyFilter = NotifyFilters.FileName | NotifyFilters.LastWrite,
                IncludeSubdirectories = true,
                Filter = "*.*"
            };
            watcher.Created += (_, e) => OnChanged(id, e.FullPath);
            watcher.Changed += (_, e) => OnChanged(id, e.FullPath);
            watcher.Deleted += (_, e) => OnDeleted(id, e.FullPath);
            watcher.Renamed += (_, e) =>
            {
                OnDeleted(id, e.OldFullPath);
                OnChanged(id, e.FullPath);
            };
            _watchers[id] = watcher;
            watcher.EnableRaisingEvents = true;
        }

        private void OnWorkspaceChanged(object? sender, WorkspaceChangeEventArgs e)
        {
            if (e.Kind == WorkspaceChangeKind.ProjectAdded && e.ProjectId is { } pid)
            {
                var project = e.NewSolution.GetProject(pid);
                if (project is not null)
                    WatchProject(project);
            }
            else if (e.Kind == WorkspaceChangeKind.ProjectRemoved && e.ProjectId is { } rid)
            {
                if (_watchers.Remove(rid, out var watcher))
                    watcher.Dispose();
            }
        }

        private void OnChanged(ProjectId id, string path)
        {
            if (!RavenFileExtensions.HasRavenExtension(path))
                return;
            var solution = _workspace.CurrentSolution;
            if (solution.GetProject(id) is not { } project)
                return;
            var document = project.Documents.FirstOrDefault(d => string.Equals(d.FilePath, path, StringComparison.OrdinalIgnoreCase));
            if (ReadSource(path) is not { } text)
                return;

            var updated = document is not null
                ? solution.WithDocumentText(document.Id, text)
                : solution.AddDocument(DocumentId.CreateNew(id), Path.GetFileName(path), text, path);
            _workspace.TryApplyChanges(updated);
        }

        private static SourceText? ReadSource(string path)
        {
            try
            {
                return SourceText.From(File.ReadAllText(path));
            }
            catch (IOException)
            {
                return null;
            }
            catch (UnauthorizedAccessException)
            {
                return null;
            }
        }

        private void OnDeleted(ProjectId id, string path)
        {
            if (!RavenFileExtensions.HasRavenExtension(path))
                return;
            var solution = _workspace.CurrentSolution;
            var document = solution.GetProject(id)?.Documents.FirstOrDefault(d => string.Equals(d.FilePath, path, StringComparison.OrdinalIgnoreCase));
            if (document is not null)
                _workspace.TryApplyChanges(solution.RemoveDocument(document.Id));
        }

        public void Dispose()
        {
            _workspace.WorkspaceChanged -= OnWorkspaceChanged;
            foreach (var watcher in _watchers.Values)
                watcher.Dispose();
            _watchers.Clear();
        }
    }
}
