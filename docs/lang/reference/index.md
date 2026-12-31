# Language reference

Find a feature by name or by the syntax you want to use.
For a first program, follow the [language tour](../../introduction.md).
To see which features you can use on each target, [compare .NET and neoCLR](target-support.md).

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
<li data-reference-topic data-keywords="let var const use if else for while loop"><a href="control-flow.md">Bindings and control flow</a><p>Choose let or var, branch on a condition, and repeat work.</p></li>
<li data-reference-topic data-keywords="int string generics dictionary [] ... where"><a href="type-system.md">Types and collections</a><p>Choose a list or array, spread elements, and constrain a type parameter.</p></li>
<li data-reference-topic data-keywords="func return lambda =>"><a href="functions.md">Functions and arguments</a><p>Set a default, name an argument, or pass a function.</p></li>
<li data-reference-topic data-keywords="+ - * / |&gt; ?? .. ..= ^ &amp;&amp;"><a href="operators.md">Operators and ranges</a><p>Look up precedence, range endpoints, and indexes from the end.</p></li>
</ul>
</section>
<section class="raven-reference-group">
<h2>Modeling data</h2>
<ul>
<li data-reference-topic data-keywords="struct |"><a href="unions.md">Records and unions</a><p>Compare data by value or describe a set of alternatives.</p></li>
<li data-reference-topic data-keywords="match if let is guard"><a href="fundamental-patterns.md">Pattern matching</a><p>Select a case and capture its data.</p></li>
<li data-reference-topic data-keywords="null ? ?. ?? ! suppression"><a href="type-system.md#nullable-types">Nullable types</a><p>Handle missing values and use a fallback.</p></li>
<li data-reference-topic data-keywords="? Some None Ok Failure"><a href="async-and-error-propagation.md">Optional and Result</a><p>Distinguish absence from failure and propagate an error.</p></li>
</ul>
</section>
<section class="raven-reference-group">
<h2>Working with libraries</h2>
<ul>
<li data-reference-topic data-keywords="out DivRem"><a href="functions.md#calling.net-methods">.NET interoperability</a><p>Capture an output argument from a method call.</p></li>
<li data-reference-topic data-keywords="async Task await cancellation"><a href="async-and-error-propagation.md#await-and-try">Asynchronous code</a><p>Await an operation and handle a failure.</p></li>
<li data-reference-topic data-keywords="! expand"><a href="lexical-structure.md#macro-calls">Macros</a><p>Distinguish a macro call from logical negation.</p></li>
</ul>
</section>
<section class="raven-reference-group">
<h2>neoCLR only</h2>
<ul>
<li data-reference-topic data-keywords="module namespace"><a href="neoclr-features.md">Modules</a><p>Organize names in a native project.</p></li>
<li data-reference-topic data-keywords="where Self struct"><a href="neoclr-features.md#native-self-contracts">Self</a><p>Refer to the implementing type in an interface.</p></li>
<li data-reference-topic data-keywords="Self::Item"><a href="neoclr-features.md#associated-types">Associated types</a><p>Let each implementation choose a related type.</p></li>
<li data-reference-topic data-keywords="&amp;"><a href="neoclr-features.md#intersection-types">Intersection types</a><p>Require several contracts on a single value.</p></li>
<li data-reference-topic data-keywords="where func"><a href="neoclr-features.md#nominal-callable-declarations">Callable types and constraints</a><p>Distinguish named signatures from structural functions.</p></li>
</ul>
</section>
</div>
<p class="raven-reference-empty" data-reference-empty hidden>No matching topics. Try a shorter term, another name, or use the site search for full-text results.</p>
