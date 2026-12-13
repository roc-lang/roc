//! Documentation extraction for Roc modules.
//!
//! This module provides the data model and extraction logic for generating
//! documentation from compiled Roc modules. It extracts doc comments, type
//! signatures, and module structure into a stable format suitable for
//! rendering to HTML, Markdown, JSON, or other output formats.

pub const DocModel = @import("DocModel.zig");
pub const extract = @import("extract.zig");
pub const render_html = @import("render_html.zig");
pub const render_markdown = @import("render_markdown.zig");
pub const search_config = @import("search_config.zig");
pub const render_type = @import("render_type.zig");

test "docs tests" {
    std.testing.refAllDecls(@import("search_config.zig"));
    std.testing.refAllDecls(@import("DocModel.zig"));
    std.testing.refAllDecls(@import("extract.zig"));
    std.testing.refAllDecls(@import("render_html.zig"));
    std.testing.refAllDecls(@import("render_markdown.zig"));
    std.testing.refAllDecls(@import("render_type.zig"));
    std.testing.refAllDecls(@import("test/builtin_docs_test.zig"));
    std.testing.refAllDecls(@import("test/link_parsing_growth_test.zig"));
}

const std = @import("std");
