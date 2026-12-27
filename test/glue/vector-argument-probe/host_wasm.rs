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
    set_report(b"FAIL vector-argument-probe RustGlue wasm32: ", message.as_bytes());
    unsafe {
        FAILURE_COUNT += 1;
    }
}

fn finish_pass() {
    let message = b"PASS glue-runtime vector-argument-probe RustGlue wasm32";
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
pub extern "C" fn roc_probe_roundtrip_u8x16(arg0: abi::RocU8x16) -> abi::RocU8x16 { arg0 }
#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_i8x16(arg0: abi::RocI8x16) -> abi::RocI8x16 { arg0 }
#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_u16x8(arg0: abi::RocU16x8) -> abi::RocU16x8 { arg0 }
#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_i16x8(arg0: abi::RocI16x8) -> abi::RocI16x8 { arg0 }
#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_u32x4(arg0: abi::RocU32x4) -> abi::RocU32x4 { arg0 }
#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_i32x4(arg0: abi::RocI32x4) -> abi::RocI32x4 { arg0 }
#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_u64x2(arg0: abi::RocU64x2) -> abi::RocU64x2 { arg0 }
#[no_mangle]
pub extern "C" fn roc_probe_roundtrip_i64x2(arg0: abi::RocI64x2) -> abi::RocI64x2 { arg0 }

#[no_mangle]
pub extern "C" fn roc_probe_exhaust_registers(
    _arg0: i64, _arg1: i64, _arg2: i64, _arg3: i64, _arg4: i64, _arg5: i64,
    _arg6: f64, _arg7: f64, _arg8: f64, _arg9: f64, _arg10: f64, _arg11: f64, _arg12: f64, _arg13: f64,
    arg14: abi::RocU8x16,
) -> abi::RocU8x16 {
    arg14
}

fn vector_from_bits<T: Copy>(bits: u128) -> T {
    assert!(core::mem::size_of::<T>() == core::mem::size_of::<u128>());
    unsafe { core::mem::transmute_copy(&bits) }
}

fn vector_bits<T: Copy>(value: T) -> u128 {
    assert!(core::mem::size_of::<T>() == core::mem::size_of::<u128>());
    unsafe { core::mem::transmute_copy(&value) }
}

fn check_provided_abi() {
    let bits = 0x0ffeedfccbbaa9988776655443322110_u128;
    let u8x16 = vector_from_bits::<abi::RocU8x16>(bits);
    let i8x16 = vector_from_bits::<abi::RocI8x16>(bits);
    let u16x8 = vector_from_bits::<abi::RocU16x8>(bits);
    let i16x8 = vector_from_bits::<abi::RocI16x8>(bits);
    let u32x4 = vector_from_bits::<abi::RocU32x4>(bits);
    let i32x4 = vector_from_bits::<abi::RocI32x4>(bits);
    let u64x2 = vector_from_bits::<abi::RocU64x2>(bits);
    let i64x2 = vector_from_bits::<abi::RocI64x2>(bits);

    unsafe {
        if vector_bits(abi::roc_provide_u8x16(u8x16)) != bits { fail("provided U8x16 mismatch"); }
        if vector_bits(abi::roc_provide_i8x16(i8x16)) != bits { fail("provided I8x16 mismatch"); }
        if vector_bits(abi::roc_provide_u16x8(u16x8)) != bits { fail("provided U16x8 mismatch"); }
        if vector_bits(abi::roc_provide_i16x8(i16x8)) != bits { fail("provided I16x8 mismatch"); }
        if vector_bits(abi::roc_provide_u32x4(u32x4)) != bits { fail("provided U32x4 mismatch"); }
        if vector_bits(abi::roc_provide_i32x4(i32x4)) != bits { fail("provided I32x4 mismatch"); }
        if vector_bits(abi::roc_provide_u64x2(u64x2)) != bits { fail("provided U64x2 mismatch"); }
        if vector_bits(abi::roc_provide_i64x2(i64x2)) != bits { fail("provided I64x2 mismatch"); }

        let exhausted = abi::roc_provide_exhaust_registers(
            1, 2, 3, 4, 5, 6, 0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5, u8x16,
        );
        if vector_bits(exhausted) != bits { fail("provided exhausted-register vector mismatch"); }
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
            set_report(b"FAIL vector-argument-probe RustGlue wasm32: ", b"unknown failure");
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
