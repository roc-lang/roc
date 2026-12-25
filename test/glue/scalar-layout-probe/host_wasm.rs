#![no_std]
#![allow(improper_ctypes)]
#![allow(improper_ctypes_definitions)]

#[path = "roc_platform_abi.rs"]
mod abi;

use core::ffi::c_void;
use core::ptr::NonNull;
use core::panic::PanicInfo;

#[panic_handler]
fn panic(_info: &PanicInfo<'_>) -> ! {
    core::arch::wasm32::unreachable()
}

const WASM_PAGE_SIZE: usize = 65_536;

static mut REPORT: [u8; 512] = [0; 512];
static mut REPORT_LEN: usize = 0;
static mut FAILURE_COUNT: usize = 0;
static mut ALLOC_COUNT: usize = 0;
static mut DEALLOC_COUNT: usize = 0;
static mut HEAP_CURSOR: usize = 0;

fn align_forward(value: usize, alignment: usize) -> usize {
    (value + alignment - 1) & !(alignment - 1)
}

fn set_report(prefix: &[u8], message: &[u8]) {
    unsafe {
        if FAILURE_COUNT != 0 {
            return;
        }
        let report = &mut *core::ptr::addr_of_mut!(REPORT);
        let mut written = 0;
        for byte in prefix {
            report[written] = *byte;
            written += 1;
        }
        for byte in message {
            if written >= report.len() {
                break;
            }
            report[written] = *byte;
            written += 1;
        }
        REPORT_LEN = written;
    }
}

fn fail(message: &str) {
    set_report(b"FAIL scalar-layout-probe RustGlue wasm32: ", message.as_bytes());
    unsafe {
        FAILURE_COUNT += 1;
    }
}

fn finish_pass() {
    let message = b"PASS glue-runtime scalar-layout-probe RustGlue wasm32";
    unsafe {
        (&mut *core::ptr::addr_of_mut!(REPORT))[..message.len()].copy_from_slice(message);
        REPORT_LEN = message.len();
    }
}

#[no_mangle]
pub extern "C" fn roc_alloc(length: usize, alignment: usize) -> NonNull<c_void> {
    unsafe {
        if HEAP_CURSOR == 0 {
            HEAP_CURSOR = core::arch::wasm32::memory_size(0) * WASM_PAGE_SIZE;
        }
        let ptr = align_forward(HEAP_CURSOR, alignment);
        let Some(end) = ptr.checked_add(length) else {
            fail("allocation overflow");
            core::arch::wasm32::unreachable();
        };
        let required_pages = (end + WASM_PAGE_SIZE - 1) / WASM_PAGE_SIZE;
        let current_pages = core::arch::wasm32::memory_size(0);
        if required_pages > current_pages && core::arch::wasm32::memory_grow(0, required_pages - current_pages) == usize::MAX {
            fail("memory grow failed");
            core::arch::wasm32::unreachable();
        }
        HEAP_CURSOR = end;
        ALLOC_COUNT += 1;
        NonNull::new_unchecked(ptr as *mut c_void)
    }
}

#[no_mangle]
pub extern "C" fn roc_dealloc(_ptr: *mut c_void, _alignment: usize) {
    unsafe {
        DEALLOC_COUNT += 1;
    }
}

#[no_mangle]
pub extern "C" fn roc_realloc(_ptr: *mut c_void, new_length: usize, alignment: usize) -> NonNull<c_void> {
    roc_alloc(new_length, alignment)
}

#[no_mangle]
pub extern "C" fn roc_dbg(_bytes: *const u8, _len: usize) {}

#[no_mangle]
pub extern "C" fn roc_expect_failed(_bytes: *const u8, _len: usize) {
    fail("roc_expect_failed");
}

#[no_mangle]
pub extern "C" fn roc_crashed(_bytes: *const u8, _len: usize) {
    fail("roc_crashed");
}

#[no_mangle]
pub extern "C" fn roc_probe_roundtrip(arg0: abi::ProbeLayoutProbe) -> abi::ProbeLayoutProbe {
    arg0
}

#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_zero_sized_wrapper(arg0: abi::ProbeZeroSizedWrapper) -> abi::ProbeZeroSizedWrapper {
    abi::ProbeZeroSizedWrapper { only: arg0.only + 1.0 }
}

#[no_mangle]
pub extern "C" fn roc_probe_spill_float_hfa(
    _arg0: f64, _arg1: f64, _arg2: f64, _arg3: f64, _arg4: f64, _arg5: f64, _arg6: f64,
    arg7: abi::ProbeNestedFloatHfa,
) -> abi::ProbeNestedFloatHfa { arg7 }

#[no_mangle]
pub extern "C" fn roc_probe_spill_integer_pair(
    _arg0: i64, _arg1: i64, _arg2: i64, _arg3: i64, _arg4: i64, _arg5: i64, _arg6: i64,
    arg7: abi::ProbeIntegerPair,
) -> abi::ProbeIntegerPair { arg7 }

#[no_mangle]
pub extern "C" fn roc_probe_align_i128(_arg0: i64, arg1: i128) -> i128 { arg1 }

#[no_mangle]
pub extern "C" fn roc_probe_spill_i128(
    _arg0: i64, _arg1: i64, _arg2: i64, _arg3: i64, _arg4: i64, arg5: i128,
) -> i128 { arg5 }

#[no_mangle]
pub extern "C" fn roc_probe_compact_stack(
    _arg0: i64, _arg1: i64, _arg2: i64, _arg3: i64,
    _arg4: i64, _arg5: i64, _arg6: i64, _arg7: i64,
    tiny: u8, short: u16, word: u32,
) -> u64 { u64::from(tiny) + u64::from(short) + u64::from(word) }

fn check_provided_abi() {
    unsafe {
        let zero_sized = abi::ProbeZeroSizedWrapper { only: 6.5 };
        if abi::roc_provide_zero_sized_wrapper(zero_sized).only != 7.5 {
            fail("provided zero-sized wrapper mismatch");
        }

        let nested_hfa = abi::ProbeNestedFloatHfa { wrapped: 12.5, raw: -7.25 };
        let nested_hfa_back = abi::roc_provide_spill_float_hfa(0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, nested_hfa);
        if nested_hfa_back.wrapped != nested_hfa.wrapped || nested_hfa_back.raw != nested_hfa.raw {
            fail("provided spilled HFA mismatch");
        }

        let pair = abi::ProbeIntegerPair { first: -0x102030405060708, second: 0x8877665544332211 };
        let pair_back = abi::roc_provide_spill_integer_pair(1, 2, 3, 4, 5, 6, 7, pair);
        if pair_back.first != pair.first || pair_back.second != pair.second {
            fail("provided spilled integer pair mismatch");
        }

        let wide_i128 = 0x00112233445566778899aabbccddeeff_i128;
        if abi::roc_provide_align_i128(9, wide_i128) != wide_i128 { fail("provided aligned i128 mismatch"); }
        if abi::roc_provide_spill_i128(1, 2, 3, 4, 5, wide_i128) != wide_i128 { fail("provided spilled i128 mismatch"); }
        let compact = abi::roc_provide_compact_stack(1, 2, 3, 4, 5, 6, 7, 8, 0x12, 0x3456, 0x789abcde);
        if compact != 0x12_u64 + 0x3456_u64 + 0x789abcde_u64 { fail("provided compact stack mismatch"); }
    }
}

#[no_mangle]
pub extern "C" fn wasm_main() -> *const u8 {
    unsafe {
        REPORT_LEN = 0;
        FAILURE_COUNT = 0;
    }
    unsafe { abi::roc_main(); }
    check_provided_abi();
    unsafe {
        if FAILURE_COUNT == 0 {
            finish_pass();
        } else if REPORT_LEN == 0 {
            set_report(b"FAIL scalar-layout-probe RustGlue wasm32: ", b"unknown failure");
        }
        core::ptr::addr_of!(REPORT) as *const u8
    }
}

#[no_mangle]
pub extern "C" fn wasm_result_len() -> usize {
    unsafe { REPORT_LEN }
}

#[no_mangle]
pub extern "C" fn wasm_alloc_count() -> usize {
    unsafe { ALLOC_COUNT }
}

#[no_mangle]
pub extern "C" fn wasm_dealloc_count() -> usize {
    unsafe { DEALLOC_COUNT }
}
