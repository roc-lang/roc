# META
~~~ini
description=A record pattern's rest lacks the fields the pattern takes out, so none of them can be updated, unset, read, or gained through a function
type=snippet
~~~
# SOURCE
~~~roc
push = |{ items, ..rest }, x| { ..rest, items: items.append(x) }

clear = |{ items: _, ..rest }| { ..rest, items: _ }

count = |{ items: _, ..rest }| rest.items.len()

strip = |{ items: _, ..rest }| rest

put_back = |record, items| { ..strip(record), items: record.items.concat(items) }

rename = |{ items: _, ..rest }, name| { ..rest, name: "${rest.name} ${name}" }
~~~
