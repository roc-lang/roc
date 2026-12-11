#![no_std]
#![allow(improper_ctypes)]
#![allow(improper_ctypes_definitions)]

#[path = "roc_platform_abi.rs"]
mod abi;

use core::ffi::c_void;
use core::ptr::NonNull;
use core::fmt::{self, Write};

unsafe extern "C" {
    fn malloc(size: usize) -> *mut c_void;
    fn free(ptr: *mut c_void);
    fn write(fd: i32, buf: *const u8, count: usize) -> isize;
    fn exit(status: i32) -> !;
}

struct ReportWriter<'a> {
    buf: &'a mut [u8],
    len: usize,
}

impl<'a> ReportWriter<'a> {
    fn new(buf: &'a mut [u8]) -> Self {
        Self { buf, len: 0 }
    }
}

impl Write for ReportWriter<'_> {
    fn write_str(&mut self, value: &str) -> fmt::Result {
        let remaining = self.buf.len().saturating_sub(self.len);
        let write_len = remaining.min(value.len());
        self.buf[self.len..self.len + write_len].copy_from_slice(&value.as_bytes()[..write_len]);
        self.len += write_len;
        Ok(())
    }
}

fn write_stderr(bytes: &[u8]) {
    unsafe {
        let _ = write(2, bytes.as_ptr(), bytes.len());
        let _ = write(2, b"\n".as_ptr(), 1);
    }
}

fn write_stderr_fmt(args: fmt::Arguments<'_>) {
    let mut buf = [0; 512];
    let len = {
        let mut writer = ReportWriter::new(&mut buf);
        let _ = writer.write_fmt(args);
        writer.len
    };
    write_stderr(&buf[..len]);
}

fn exit_failure() -> ! {
    unsafe { exit(1) }
}

#[panic_handler]
fn panic(_: &core::panic::PanicInfo<'_>) -> ! {
    exit_failure()
}

#[no_mangle]
pub extern "C" fn rust_eh_personality() {}

static mut ALLOC_COUNT: usize = 0;
static mut DEALLOC_COUNT: usize = 0;
static mut FAILURE_COUNT: usize = 0;
static mut REPORT: [u8; 512] = [0; 512];
static mut REPORT_LEN: usize = 0;

fn align_forward(value: usize, alignment: usize) -> usize {
    (value + alignment - 1) & !(alignment - 1)
}

fn fail(message: &str) {
    unsafe {
        if FAILURE_COUNT == 0 {
            let prefix = b"FAIL type-catalog RustGlue: ";
            let report = &mut *core::ptr::addr_of_mut!(REPORT);
            let mut written = 0;
            for byte in prefix {
                report[written] = *byte;
                written += 1;
            }
            for byte in message.as_bytes() {
                if written >= report.len() {
                    break;
                }
                report[written] = *byte;
                written += 1;
            }
            REPORT_LEN = written;
        }
        FAILURE_COUNT += 1;
    }
}

// Each allocation keeps malloc's pointer and its alignment in the two words
// below it, so a free at another alignment is reported instead of made.
#[no_mangle]
pub extern "C" fn roc_alloc(length: usize, alignment: usize) -> NonNull<c_void> {
    let word = core::mem::size_of::<usize>();
    let total = length + alignment - 1 + 2 * word;
    let raw = unsafe { malloc(total.max(1)) as *mut u8 };
    if raw.is_null() {
        fail("malloc failed");
        exit_failure();
    }
    let aligned = align_forward(unsafe { raw.add(2 * word) } as usize, alignment);
    unsafe {
        *((aligned - word) as *mut usize) = raw as usize;
        *((aligned - 2 * word) as *mut usize) = alignment;
        ALLOC_COUNT += 1;
    }
    unsafe { NonNull::new_unchecked(aligned as *mut c_void) }
}

#[no_mangle]
pub extern "C" fn roc_dealloc(ptr: *mut c_void, alignment: usize) {
    if ptr.is_null() {
        return;
    }
    let word = core::mem::size_of::<usize>();
    unsafe {
        if *((ptr as usize - 2 * word) as *const usize) != alignment {
            fail("freed an allocation at another alignment than it was made with");
            return;
        }
        let raw = *((ptr as usize - word) as *const usize) as *mut c_void;
        free(raw);
        DEALLOC_COUNT += 1;
    }
}

#[no_mangle]
pub extern "C" fn roc_realloc(ptr: *mut c_void, new_length: usize, alignment: usize) -> NonNull<c_void> {
    if !ptr.is_null() {
        roc_dealloc(ptr, alignment);
    }
    roc_alloc(new_length, alignment)
}

#[no_mangle]
pub extern "C" fn roc_dbg(bytes: *const u8, len: usize) {
    let slice = unsafe { core::slice::from_raw_parts(bytes, len) };
    write_stderr(slice);
}

#[no_mangle]
pub extern "C" fn roc_expect_failed(_bytes: *const u8, _len: usize) {
    fail("roc_expect_failed");
}

#[no_mangle]
pub extern "C" fn roc_crashed(_bytes: *const u8, _len: usize) {
    fail("roc_crashed");
    exit_failure();
}

#[no_mangle]
pub extern "C" fn roc_catalog_roundtrip(arg0: abi::EmptyOrPairOrPayloadOrRecursive) -> abi::EmptyOrPairOrPayloadOrRecursive {
    arg0
}

#[no_mangle]
pub extern "C" fn roc_catalog_single_no_payload() {}

#[no_mangle]
pub extern "C" fn roc_catalog_single_payload_roundtrip(arg0: abi::CatalogPayload) -> abi::CatalogPayload {
    arg0
}

#[no_mangle]
pub extern "C" fn roc_catalog_multi_payload_roundtrip(arg0: abi::Stepped) -> abi::Stepped {
    if arg0._0 != 21 || arg0._1.len() != 3 {
        fail("multi-payload argument mismatch");
    }
    abi::Stepped { _0: arg0._0 + 1, _1: arg0._1 }
}

fn expect_str(value: &abi::RocStr, expected: &[u8], label: &str) {
    if value.as_slice() != expected {
        fail(label);
    }
}

fn run_contract() {
    let point = unsafe { abi::roc_point() };
    if point.x != -17 || point.y != 42 {
        fail("point mismatch");
    }

    let structural = unsafe { abi::roc_structural() };
    if structural.count != 19 {
        fail("structural count mismatch");
    }
    expect_str(&structural.name, b"catalog", "structural name mismatch");
    if structural.nested.byte != 7 || !structural.nested.flag {
        fail("structural nested mismatch");
    }

    let mut result_a = unsafe { abi::roc_result_a() };
    if result_a.tag != abi::AResultTag::Ok {
        fail("A.Result tag mismatch");
    }
    let ok = unsafe { result_a.take_payload_ok_unchecked() };
    expect_str(&ok, b"alpha", "A.Result payload mismatch");

    let mut result_b = unsafe { abi::roc_result_b() };
    if result_b.tag != abi::BResultTag::Err {
        fail("B.Result tag mismatch");
    }
    let err = unsafe { result_b.take_payload_err_unchecked() };
    if err.code != 5 {
        fail("B.Result code mismatch");
    }
    expect_str(&err.message, b"bravo", "B.Result message mismatch");

    let dec = abi::RocDec { num: 1_250_000_000_000_000_000i128 };
    if unsafe { abi::roc_dec(dec) }.num != dec.num {
        fail("Dec identity mismatch");
    }
    if i128::from(unsafe { abi::roc_i128(abi::RocI128::from(-123456789_i128)) }) != -123456789 {
        fail("I128 identity mismatch");
    }
    if u128::from(unsafe { abi::roc_u128(abi::RocU128::from(123456789_u128)) }) != 123456789 {
        fail("U128 identity mismatch");
    }

    // 128-bit values are 16-aligned: releasing the list and the box must free
    // the allocations Roc made, at the alignment Roc made them with.
    let deallocs_before_wide = unsafe { DEALLOC_COUNT };
    {
        let wide_list = unsafe { abi::roc_wide_list_owned(abi::RocI128::from(-1_i128)) };
        let items = wide_list.as_slice();
        if items.len() != 3 || i128::from(items[0]) != -1 || i128::from(items[1]) != 2 || i128::from(items[2]) != -3 {
            fail("I128 list mismatch");
        }
        let wide_box = unsafe { abi::roc_wide_box_owned(abi::RocI128::from(-7_i128)) };
        if i128::from(unsafe { **wide_box }) != -7 {
            fail("I128 box mismatch");
        }
    }
    if unsafe { DEALLOC_COUNT } != deallocs_before_wide + 2 {
        fail("I128 list and box were not freed");
    }
    let wide_record = unsafe { abi::roc_wide_record() };
    if wide_record.byte != 7 || i128::from(wide_record.wide) != -5 || u128::from(wide_record.count) != 9 {
        fail("wide record mismatch");
    }

    let stepped = unsafe { abi::roc_multi_payload() };
    if stepped._0 != 22 {
        fail("multi-payload first payload mismatch");
    }
    if stepped._1.as_slice() != [3u64, 5, 8] {
        fail("multi-payload second payload mismatch");
    }
    let zero_sized = abi::CatalogZeroSizedWrapper { only: 6.5 };
    if unsafe { abi::roc_zero_sized_wrapper(zero_sized) }.only != 7.5 {
        fail("zero-sized wrapper mismatch");
    }
}

#[no_mangle]
pub extern "C" fn main(_argc: i32, _argv: *const *const u8) -> i32 {
    run_contract();
    unsafe {
        if FAILURE_COUNT != 0 {
            let alloc_count = ALLOC_COUNT;
            let dealloc_count = DEALLOC_COUNT;
            let message = if REPORT_LEN == 0 {
                b"FAIL type-catalog RustGlue: unknown failure".as_slice()
            } else {
                &(&*core::ptr::addr_of!(REPORT))[..REPORT_LEN]
            };
            write_stderr(message);
            write_stderr_fmt(format_args!("alloc={} dealloc={}", alloc_count, dealloc_count));
            return 1;
        }
        let alloc_count = ALLOC_COUNT;
        let dealloc_count = DEALLOC_COUNT;
        write_stderr_fmt(format_args!(
            "PASS glue-runtime type-catalog RustGlue native alloc={} dealloc={}",
            alloc_count, dealloc_count
        ));
    }
    0
}
