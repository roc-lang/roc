# META
~~~ini
description=Renderer coverage for a match that names every tag of a non-exhaustive nominal type but has no default branch
type=reporting
~~~
# SOURCE
~~~roc
Origin := [ListMap, IterMap, ..]

name : Origin -> Str
name = |origin| match origin {
    ListMap => "list map"
    IterMap => "iter map"
}
~~~
# EXPECTED
NON EXHAUSTIVE MATCH - reporting_match_non_exhaustive_nominal.md:4:17:4:22
# REPORT
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Non Exhaustive Match")
		(region (start 4 17) (end 4 22))
		(headline
			(reflow "This match expression doesn't cover all possible cases."))
		(document
			(source-region (file "reporting_match_non_exhaustive_nominal.md") (start 4 17) (end 4 22) (annotation error) (line-text "name = |origin| match origin {"))
			(line-break)
			(reflow "The value being matched on has type:")
			(line-break)
			(text "        ")
			(annotated type "Origin")
			(line-break)
			(line-break)
			(reflow "Missing patterns:")
			(line-break)
			(text "    ")
			(annotation-start code-block)
			(indent 1)
			(text "_")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated type "Origin")
			(reflow " ")
			(reflow "is declared non-exhaustive: its tag list ends with")
			(reflow " ")
			(annotated code "..")
			(reflow ", so it may gain more tags later.")
			(reflow " ")
			(reflow "A match on it needs a branch that handles tags it does not list yet, even when every tag it lists today has a branch.")
			(line-break)
			(line-break)
			(reflow "Hint: Add branches to handle these cases, or use")
			(reflow " ")
			(annotated keyword "_")
			(reflow " ")
			(reflow "to match anything."))))
~~~
# CLI
~~~text
── ✗ non exhaustive match ─────── reporting_match_non_exhaustive_nominal.md:4:17

This match expression doesn't cover all possible cases.

name = |origin| match origin {
                ^^^^^

The value being matched on has type:
        Origin

Missing patterns:
        _

Origin is declared non-exhaustive: its tag list ends with .., so it may gain
more tags later. A match on it needs a branch that handles tags it does not
list yet, even when every tag it lists today has a branch.

Hint: Add branches to handle these cases, or use _ to match anything.

~~~
# MARKDOWN
~~~markdown
**Non Exhaustive Match**
This match expression doesn't cover all possible cases.
```roc
name = |origin| match origin {
```
                ^^^^^

The value being matched on has type:
        _Origin_

Missing patterns:
        _

_Origin_ is declared non-exhaustive: its tag list ends with `..`, so it may gain more tags later. A match on it needs a branch that handles tags it does not list yet, even when every tag it lists today has a branch.

Hint: Add branches to handle these cases, or use `_` to match anything.

~~~
# HTML
~~~html
<div class="report error">
<h1 class="report-title">non exhaustive match</h1>
<div class="report-content">
This match expression doesn&#39;t cover all possible cases.<br>
<div class="source-region"><pre class="error">name = |origin| match origin {
                ^^^^^
</pre></div><br>
The value being matched on has type:<br>
        <span class="type">Origin</span><br>
<br>
Missing patterns:<br>
    <pre class="code-block">&nbsp;&nbsp;&nbsp;&nbsp;_</pre><br>
<br>
<span class="type">Origin</span> is declared non-exhaustive: its tag list ends with <code class="code">..</code>, so it may gain more tags later. A match on it needs a branch that handles tags it does not list yet, even when every tag it lists today has a branch.<br>
<br>
Hint: Add branches to handle these cases, or use <span class="keyword">_</span> to match anything.</div>
</div>
~~~
# LSP
~~~text
This match expression doesn't cover all possible cases.
name = |origin| match origin {
                ^^^^^

The value being matched on has type:
        Origin

Missing patterns:
      _

Origin is declared non-exhaustive: its tag list ends with .., so it may gain more tags later. A match on it needs a branch that handles tags it does not list yet, even when every tag it lists today has a branch.

Hint: Add branches to handle these cases, or use _ to match anything.
~~~
