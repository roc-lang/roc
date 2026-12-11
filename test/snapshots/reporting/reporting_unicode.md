# META
~~~ini
description=Renderer coverage for diagnostics whose source line contains multibyte Unicode content
type=reporting
~~~
# SOURCE
~~~roc
greeting : U64
greeting = "héllo 🐢"
~~~
# EXPECTED
TYPE MISMATCH - reporting_unicode.md:2:12:2:25
# REPORT
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 2 12) (end 2 25))
		(headline
			(reflow "This string literal is being used where a non-string type is needed."))
		(document
			(source-region (file "reporting_unicode.md") (start 2 12) (end 2 25) (annotation error) (line-text "greeting = \"héllo 🐢\""))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "U64")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "String literals can only have the type")
			(reflow " ")
			(annotated code "Str")
			(reflow ", or another type with a")
			(reflow " ")
			(annotated code "from_quote")
			(reflow " ")
			(reflow "method."))))
~~~
# CLI
~~~text
── ✗ type mismatch ─────────────────────────────────── reporting_unicode.md:2:12

This string literal is being used where a non-string type is needed.

greeting = "héllo 🐢"
           ^^^^^^^^^^

Other code expects this to have the type:

    U64

String literals can only have the type Str, or another type with a from_quote
method.

~~~
# MARKDOWN
~~~markdown
**Type Mismatch**
This string literal is being used where a non-string type is needed.
```roc
greeting = "héllo 🐢"
```
           ^^^^^^^^^^

Other code expects this to have the type:

    U64

String literals can only have the type `Str`, or another type with a `from_quote` method.

~~~
# HTML
~~~html
<div class="report error">
<h1 class="report-title">type mismatch</h1>
<div class="report-content">
This string literal is being used where a non-string type is needed.<br>
<div class="source-region"><pre class="error">greeting = &quot;héllo 🐢&quot;
           ^^^^^^^^^^
</pre></div><br>
Other code expects this to have the type:<br>
<br>
<pre class="code-block">&nbsp;&nbsp;&nbsp;&nbsp;U64</pre><br>
<br>
String literals can only have the type <code class="code">Str</code>, or another type with a <code class="code">from_quote</code> method.</div>
</div>
~~~
# LSP
~~~text
This string literal is being used where a non-string type is needed.
greeting = "héllo 🐢"
           ^^^^^^^^^^

Other code expects this to have the type:

  U64

String literals can only have the type Str, or another type with a from_quote method.
~~~
