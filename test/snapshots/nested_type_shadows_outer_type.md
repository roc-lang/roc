# META
~~~ini
description=A nested type named like a type outside its block shadows that type and warns, whichever of the two is declared first
type=file:Shadow.roc
~~~
# SOURCE
~~~roc
Shadow := [].{
    Before := [Outer]

    Block := [].{
        Before := [Inner]
        After := [Inner]
    }

    After := [Outer]
}
~~~
