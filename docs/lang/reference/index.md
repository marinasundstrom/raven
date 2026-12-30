# Language reference

Find a feature by name or by the syntax you want to use.
For a first program, follow the [language tour](../../introduction.md).

<div class="raven-reference-finder" data-reference-finder hidden>
  <label for="reference-query">Find a language feature</label>
  <div class="raven-reference-search"><input id="reference-query" type="search" placeholder="Try records, lambda, nullable, ?, or !" aria-controls="reference-topics" autocomplete="off"><button type="button" data-reference-clear>Clear</button></div>
  <p data-reference-count role="status" aria-live="polite" aria-atomic="true"></p>
</div>

<div id="reference-topics" class="raven-reference-topics">
<section class="raven-reference-group">
<h2>Values and functions</h2>
<ul>
<li data-reference-topic data-keywords="identifier @ backticks namespace"><a href="lexical-structure.md">Names and imports</a><p>Call a library member or use a keyword as a name.</p></li>
<li data-reference-topic data-keywords="if else while loop"><a href="../features/values-and-functions.md">Bindings and control flow</a><p>Choose let or var, branch on a condition, and repeat work.</p></li>
<li data-reference-topic data-keywords="int string generics dictionary [] ... where"><a href="type-system.md">Types and collections</a><p>Choose a list or array, spread elements, and constrain a type parameter.</p></li>
<li data-reference-topic data-keywords="func return lambda =>"><a href="functions.md">Functions and arguments</a><p>Set a default, name an argument, or pass a function.</p></li>
</ul>
</section>
<section class="raven-reference-group">
<h2>Modeling data</h2>
<ul>
<li data-reference-topic data-keywords="enum struct |"><a href="../features/data-modeling.md">Records, classes, and unions</a><p>Choose a type for a value, an object, or a set of alternatives.</p></li>
<li data-reference-topic data-keywords="match if let is guard"><a href="../features/patterns.md">Pattern matching</a><p>Select a case and capture its data.</p></li>
<li data-reference-topic data-keywords="null ? ?. ?? ! suppression"><a href="../nullability.md">Nullable types</a><p>Handle missing values and use a fallback.</p></li>
<li data-reference-topic data-keywords="? Some None Ok Failure"><a href="../features/option-and-result.md">Optional and Result</a><p>Distinguish absence from failure and propagate an error.</p></li>
</ul>
</section>
<section class="raven-reference-group">
<h2>Working with libraries</h2>
<ul>
<li data-reference-topic data-keywords="out ref NuGet"><a href="../features/dotnet-interop.md">.NET interoperability</a><p>Import generic types and call methods with output arguments.</p></li>
<li data-reference-topic data-keywords="async Task await cancellation"><a href="../features/async.md">Asynchronous code</a><p>Await an operation or consume a stream.</p></li>
<li data-reference-topic data-keywords="! quote attached"><a href="../features/macros.md">Macros</a><p>Use a macro in an expression or declaration.</p></li>
</ul>
</section>
<section class="raven-reference-group">
<h2>neoCLR only</h2>
<ul>
<li data-reference-topic data-keywords="&amp; where func"><a href="neoclr-features.md">Modules and native types</a><p>Use Self, associated types, intersections, and nominal callables.</p></li>
</ul>
</section>
</div>
<p class="raven-reference-empty" data-reference-empty hidden>No matching topics. Try a shorter term, another name, or use the site search for full-text results.</p>
