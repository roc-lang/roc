//! A platform function whose match closes a tag row holding the app's type:
//! pairing the platform with an app gives the row the app's type, so the
//! closed row nodes checking published for the platform's schemes name the
//! rows the paired signatures have.

const harness = @import("lower_to_lir_harness.zig");

const app_path = "test/postcheck/platform_closed_row_names_app_type/app.roc";

test "Boxy lowers platform functions whose closed tag rows hold the app's type" {
    try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = .boxy });
}

test "LSS lowers platform functions whose closed tag rows hold the app's type" {
    try harness.expectAppPathLowersToLirWithOptions(app_path, .{ .specialization_strategy = .lss });
}
