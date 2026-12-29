# A `?` whose error row ends in the annotated result's own rigid tail is
# included by its tags, so the function may add tags of its own
# (design.md "Try Return-Row Composition").
QuestionSharedRigidTail := {}

lookup : I64 -> Try(I64, [NotFound])
lookup = |n| if n == 0 Err(NotFound) else Ok(n)

save : I64, (I64 -> Try({}, [DbErr(Str), ..others])) -> Try({}, [NotFound, DbErr(Str), ..others])
save = |n, step| {
    found = lookup(n)?
    step(found)?
    Ok({})
}

queue : I64 -> Try({}, [DbErr(Str), JobErr(Str)])
queue = |n| if n == 1 Err(DbErr("locked")) else if n == 2 Err(JobErr("full")) else Ok({})

expect Str.inspect(save(2, queue)) == "Err(JobErr(\"full\"))"
expect Str.inspect(save(1, queue)) == "Err(DbErr(\"locked\"))"
expect Str.inspect(save(0, queue)) == "Err(NotFound)"
expect Str.inspect(save(3, queue)) == "Ok({})"
