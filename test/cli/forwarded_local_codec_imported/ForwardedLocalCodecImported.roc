# Every codec here is built in this module for a type another module declares
# in a function body, whose methods are local procedures of that module.
ForwardedLocalCodecImported :: [].{}

import ForwardedLocalCodecImportedLib

Job := [Pending, Failed].{
    status : Job -> [Ok(Str), Err(Str)]
    status = |job| match job {
        Pending => Ok("cv")
        Failed => Err("broken")
    }

    label : Job -> Str
    label = |_| "job"
}

Only := [One].{
    status : Only -> [Ok(Str)]
    status = |_| Ok("only")

    label : Only -> Str
    label = |_| "only"
}

expect ForwardedLocalCodecImportedLib.forward_format(Job.Pending)({ count: 7 }, "n") == Ok("n7")
expect ForwardedLocalCodecImportedLib.forward_custom(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.forward_custom(Job.Failed)("") == Ok("Err(broken)")
expect ForwardedLocalCodecImportedLib.forward_with_own(Job.Pending)("") == Ok("jobOk(cv)")
expect ForwardedLocalCodecImportedLib.forward_with_own(Job.Failed)("") == Ok("jobErr(broken)")
expect ForwardedLocalCodecImportedLib.with_sibling(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.forward_sibling(Only.One)("") == Ok("Ok(only)")
expect ForwardedLocalCodecImportedLib.forward_twice(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.forward_twice(Job.Failed)("") == Ok("Err(broken)")
expect ForwardedLocalCodecImportedLib.via_closure(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.via_closure_generic(Job.Failed)("") == Ok("Err(broken)")
expect ForwardedLocalCodecImportedLib.via_alias(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.via_local_alias(Job.Failed)("") == Ok("Err(broken)")
expect ForwardedLocalCodecImportedLib.via_method(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.via_method_alias(Job.Failed)("") == Ok("Err(broken)")
expect ForwardedLocalCodecImportedLib.via_method_alias_dict(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.via_generic_local(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.via_plain_alias(Job.Failed)("") == Ok("Err(broken)")
expect ForwardedLocalCodecImportedLib.via_plain_local_alias(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.fwd_plain(Job.Pending)("") == Ok("Ok(cv)")
expect ForwardedLocalCodecImportedLib.fwd(Job.Failed)("") == Ok("Err(broken)")
expect {
    go = |y| ForwardedLocalCodecImportedLib.with_custom(y)
    go(Job.Failed)("") == Ok("Err(broken)")
}
