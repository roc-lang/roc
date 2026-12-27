# META
~~~ini
description=Docs show the .. ending a non-exhaustive nominal declaration's tags, including nested declarations and a private one renamed by a public alias
type=docs
~~~
# SOURCE
## main.roc
~~~roc
package [Origin, Plain, Wrapper] {}
~~~
## Origin.roc
~~~roc
## Where a value came from. More origins may be added later.
Origin := [ListMap, IterMap, ..].{
	## A nested non-exhaustive type.
	Step := [Map(U64), ..]
}
~~~
## Plain.roc
~~~roc
## An exhaustive type, for comparison.
Plain := [A, B]
~~~
## Wrapper.roc
~~~roc
import Hidden

Wrapper := [].{
	Kind : Hidden

	first : Kind
	first = Hidden.First
}
~~~
## Hidden.roc
~~~roc
Hidden := [First, Second, ..]
~~~
# DOCS
~~~clojure
(package-docs
  (name "test-app")
  (mod
    (name "Origin")
    (package "mod")
    (kind type_mod)
    (doc "Where a value came from. More origins may be added later.")
    (entry
      (name "Origin")
      (kind nominal)
      (type "Origin := " (tag-union (open) (tag "ListMap") (tag "IterMap")))
      (doc "Where a value came from. More origins may be added later.")
      (entry
        (name "Step")
        (kind nominal)
        (type "Step := " (tag-union (open) (tag "Map" (type-ref (name "U64")))))
        (doc "A nested non-exhaustive type.")
      )
    )
  )
  (mod
    (name "Plain")
    (package "mod")
    (kind type_mod)
    (doc "An exhaustive type, for comparison.")
    (entry
      (name "Plain")
      (kind nominal)
      (type "Plain := " (tag-union (tag "A") (tag "B")))
      (doc "An exhaustive type, for comparison.")
    )
  )
  (mod
    (name "Wrapper")
    (package "mod")
    (kind type_mod)
    (entry
      (name "Wrapper")
      (kind nominal)
      (type "Wrapper := " (tag-union))
      (entry
        (name "first")
        (kind value)
        (type (type-ref (mod "mod.Wrapper") (name "Wrapper.Kind")))
      )
      (entry
        (name "Kind")
        (kind nominal)
        (type "Kind := " (tag-union (open) (tag "First") (tag "Second")))
      )
    )
  )
)
~~~
