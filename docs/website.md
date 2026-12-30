# Building the Raven website

See the [editorial guidelines](#editorial-guidelines) when writing or
reviewing public pages.

Run `scripts/build-docs.sh` to build the compiler, libraries, and RavenDoc
website in `_site`. Use `--no-build` with current build outputs and `--serve`
to preview at http://localhost:8080.

`docs/ravendoc.json` selects public pages explicitly. Section `toc.yml` files
supply navigation and can introduce pages; development records are not globbed
into the site. Existing article paths and library API paths are preserved.
The API menu links to Raven.Core, Raven.Macros, and Raven.CodeAnalysis.

`docs/assets` owns the shared theme/highlighting and website-specific landing
styles, tabs, reference finder and playground links. RavenDoc supplies the page
shell, accessible navigation, and light/dark theme controls.

The website workflow adds the WebAssembly playground and component showcase,
then build provenance, navigation/browser validation and production analytics.
Publication remains a separate manual GitHub Pages workflow; a local build does
not deploy. `scripts/build-playground-site.sh` and
`scripts/build-html-macro-site.sh` build the two application surfaces.

The Getting started area keeps one guide/tool/library hierarchy (`navigationScope:
site`). Language reference is an explicit `navigationSections` boundary at
`lang/reference`, using that folder's `toc.yml`. Navigation stays stable within each
navbar destination. Library API pages intentionally use the API browser, and the
playground remains a separate interactive application.

Receiver member lists opt into the extension namespaces provided by the documented
libraries: `System`, `System.Collections.Generic`, `System.Linq`,
`Raven.CodeAnalysis`, `Raven.CodeAnalysis.Syntax` and `Raven.CodeAnalysis.Text`.
RavenDoc uses semantic applicability, including generic receiver shapes and
constraints, and only contributes members from the documented assembly. This
keeps `Optional<T>` and compiler API member lists connected to their extensions
without importing unrelated framework extensions. Extensions of external .NET
types remain browsable on their extension pages; the site does not publish a copy
of the entire .NET API reference.

## Code samples

Label fenced examples with their language. Use `xml` for project files,
`bash` or `sh` for shell commands, and `javascript` or `js` for browser scripts.
RavenDoc also recognizes JSON, C#, C, Rust, SQL, HTTP, TOML, INI, Markdown,
PowerShell and neoIL. Use `text` for output. Unknown and unlabeled examples
stay plain. Highlighting runs locally in the browser.

To refresh the bundled grammars, install the Playground dependencies and run
`scripts/update-ravendoc-languages.sh`. Keep the version aligned with the
vendored Highlight.js core. Run `node scripts/test-docs-browser.mjs` after
rebuilding the site to check rendering and sample text.

## What belongs on the website

Publish primary documentation directly when it helps someone write, run,
debug, or extend a Raven program. A guide can live alongside the code it
describes. Maintain one source for that guide.

Keep formal specifications, grammar, compiler design, test evidence,
release procedures, and proposals in the repository. When a topic serves
both audiences, give readers a short guide to the task. For example,
[choosing a target](tools/target-platforms.md) covers application requirements.
The [compiler target notes](compiler/target-platforms.md) record implementation
decisions and validation. Keep contributor links in the repository README
and development indexes.

The language finder uses `lang/reference/`. The full specification stays
under `lang/spec/`. RavenDoc's `output` preserves familiar URLs for replacement
guides, including `lang/spec/functions.html`. Link Markdown to the public
source, even when the published URL uses a different folder.

Review `pages`, `resources` and every linked `toc.yml` together. Removing a
sidebar entry alone leaves the article searchable. Adding a topic to a
table of contents can publish a file. Run `node scripts/test-docs-browser.mjs _site`
after building the site to check the published list, search and links.

## Editorial guidelines

Raven and neoCLR share RavenDoc and a common approach to
[editing a platform page](https://github.com/marinasundstrom/neoCLR/blob/main/docs/design/feature-pages.md#editing-a-platform-page).
A reader moving between the sites should recognize how to find a guide, run
an example, and look up a contract. Give Raven its own voice through the
examples. Start with a .NET task and show which decision the language helps
the reader express. Keep Raven’s violet theme, language examples, and SDK
instructions distinct from neoCLR’s platform and runtime guides.

### Choose the reader’s question

Start with what the reader is likely to know. Explain what the operation
does and show the result. Reserve comparisons with .NET or C# for dedicated
pages such as [Raven for C# developers](raven-for-csharp-developers.md).
Mention .NET where readers need it to install tools, choose a target or use
a library.

| Page | Start with | Keep close to the example |
| --- | --- | --- |
| Homepage | What can I write in Raven? | One runnable program, what it prints, and how to change it |
| Feature guide | When would I choose this construct? | One decision, the usual spelling, and a link to the rule |
| Tutorial | What will I have working at the end? | Prerequisites, commands in order, and a result after each step |
| Application guide | What kind of project do I need? | A runnable sample, inputs, visible results, and how to build or deploy it |
| Language reference | How do I use this syntax? | A short example, its result, and relevant target differences |
| API reference | What can I pass and what do I get back? | Signature, inputs, return values, failure behavior, and relevant examples |
| Release status | Can I use this in the released SDK? | The release or development status, requirements, and limits that affect the decision |

### Write a language reference entry

Start with the form a reader might search for. State what it means, show a
small example and give its result. Change one input if it explains a boundary,
such as the difference between an inclusive and an exclusive range. Use a
table when the question is which spelling to use.

Group related forms on one page. Give each a heading and link directly to it
from the reference menu and finder. For example, someone looking up
[associated types](lang/reference/neoclr-features.md#associated-types) should
land on the declaration and its use. Link to a feature guide for a longer
application example. Keep the grammar and implementation details in the
repository.

### Show the behavior

- **Change one input.** In [Raven in 60 seconds](raven-in-60-seconds.md),
  set the weight to zero. The change from a price to a rejection explains
  why each union case carries different data.
- **Compare two choices.** When a lookup has no match, does the caller need
  a reason? Use that question to introduce [Optional and Result](lang/features/option-and-result.md).
  Name the .NET operation when explaining a Raven projection. Avoid generalizing
  from one overload to an entire framework.
- **Follow a request.** Trace `GET /pets/1` from the route to the handler and
  Rex in the [web API sample](workloads/web-api.md). Show the response or
  observable state change. Check default branches against the running example.
- **Choose the right scale.** A complete program needs imports, any required
  packages, and a way to run it. A fragment can rely on a linked definition
  or a preceding step. Mark the dependency before the fragment. Add a
  Playground link only for a complete example that runs in the browser.

### Keep the article focused

Write short, concrete headings and address the reader directly. Assume
programming experience on the tour. Explain programming terms as they arise
in the beginner guide. In the C# guide, emphasize where familiar syntax
changes meaning or where .NET conventions carry over. Keep precise language
rules and API contracts available to readers arriving directly from search.

Give setup instructions on the site. Link to source for a complete project,
to an API at its first useful mention, and to the language finder for related examples.
Keep links outside copyable code. Put a limitation beside the operation it
affects. Describe shared preview status once. Keep implementation history,
test logs, measurements, and proposals in their respective repository documents.

### Review before publication

1. Can the reader tell what to do or decide from the first paragraph?
2. Run changed examples and commands with the documented SDK. Check outputs,
   including culture-sensitive numbers, failure cases, and prerequisites.
   Verify a Playground example in the browser as well.
3. Check release claims against the SDK being documented. Separate changes
   on `main`, experiments, and proposals from released behavior. Apply the
   [target conventions](#target-availability-in-published-content).
4. Remove repeated setup and links. Preserve bookmarks when moving content.
   Link to the new home of any detail readers still need.
5. Check the generated page on a phone-sized viewport and desktop, in light
   and dark modes. Verify code contrast, wrapping, keyboard navigation, and
   the links into the Playground and API reference.

## Target availability in published content

.NET remains the primary/default target. Keep existing samples, walkthroughs,
SDK instructions and the landing-page focus on .NET. Explicit native examples
select neoCLR; integrating its backend does not retarget the existing corpus.

Keep shared language features unmarked. Mark an exclusive feature or representation
with **.NET only** or **neoCLR only** at the owning section or example, not as a
page-wide label when the page mixes shared and exclusive behavior. Use the same
wording in the language reference, tour, feature descriptions and grammar comments.
Explain library dependencies separately, and label temporary implementation gaps
as current limitations rather than permanent exclusivity. The
[target availability guide](tools/target-platforms.md#reading-target-availability)
and [language reference](lang/reference/index.md) explain this convention to readers.

One Raven highlighting grammar recognizes source for both targets. Colorization
is not a compatibility check; the compiler and language server report invalid
constructs using the selected project's target. Keep .NET-only deployment examples
and native runtime examples explicit, including their execution mode where relevant.

Describe language semantics first. Structural unions are shared; explain their
.NET carrier and neoCLR structural runtime representations only where behavior,
interop or limits make the distinction relevant. Intersection types are neoCLR
only, but `A & B` in generic constraints is also supported on .NET as shorthand
for ordinary conjunctive bounds. Do not mark that shared syntax as exclusive.

### Exclusive feature grouping

Keep .NET as the default learning path. Group neoCLR-exclusive language features
in the language reference navigation and feature finder, under **neoCLR only**.
The [grouped reference](lang/reference/neoclr-features.md) includes native Self contracts,
associated types, nominal callable declarations,
intersection types and structural function category constraints. Link from shared
feature pages to that group; keep shared unions and lowercase `self` outside it.
Document module/namespace spelling as a target distinction without implying that
the shared parser gates the keyword or that it selects a target.
