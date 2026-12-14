//! Roc code formatter module - provides formatting functionality for Roc source code.
//! This module re-exports the main formatting API from fmt.zig.

const std = @import("std");
const fmt = @import("fmt.zig");

pub const FormattingResult = fmt.FormattingResult;
pub const FormatAstError = fmt.FormatAstError;
pub const FormatFileError = fmt.FormatFileError;
pub const FormatPathError = fmt.FormatPathError;
pub const FormatStdinError = fmt.FormatStdinError;
pub const FormatParseError = fmt.FormatParseError;
pub const FormatTestError = fmt.FormatTestError;
pub const Options = fmt.Options;
pub const BuiltinFacts = fmt.BuiltinFacts;
pub const formatPath = fmt.formatPath;
pub const formatFilePath = fmt.formatFilePath;
pub const formatStdin = fmt.formatStdin;
pub const formatAst = fmt.formatAst;
pub const formatAstWithOptions = fmt.formatAstWithOptions;
pub const formatHeader = fmt.formatHeader;
pub const redundantOpenExtensions = fmt.redundantOpenExtensions;
pub const formatStatement = fmt.formatStatement;
pub const formatExpr = fmt.formatExpr;
pub const moduleFmtsStable = fmt.moduleFmtsStable;
pub const moduleFmtsStableWithOptions = fmt.moduleFmtsStableWithOptions;
pub const FormatPreservingAstError = fmt.FormatPreservingAstError;
pub const moduleFmtsStablePreservingAst = fmt.moduleFmtsStablePreservingAst;
pub const moduleFmtsStablePreservingAstWithOptions = fmt.moduleFmtsStablePreservingAstWithOptions;
pub const formattingPreservesMeaning = fmt.formattingPreservesMeaning;

test "fmt tests" {
    std.testing.refAllDecls(@This());
    std.testing.refAllDecls(@import("fmt.zig"));
    std.testing.refAllDecls(@import("open_rows.zig"));
    std.testing.refAllDecls(@import("open_rows_test.zig"));
}
