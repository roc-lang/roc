#![no_std]

mod roc_platform_abi;
use roc_platform_abi as abi;

// These are record aliases whose names would be occupied by phantom payload
// declarations if name reservation used source arity instead of ABI layout.
pub unsafe fn reserved_names(input: u8) -> (abi::ShapesNestedPayload, abi::ShapesMixedEmptyPayload) {
    unsafe {
        (abi::roc_nested_payload(input), abi::roc_mixed_empty_payload(input))
    }
}

const _: () = assert!(core::mem::size_of::<abi::ShapesFirstScopeResult>() == 1);
const _: () = assert!(core::mem::size_of::<abi::ShapesSecondScopeResult>() == 1);
const _: () = assert!(core::mem::size_of::<abi::ShapesNested>() == 1);
const _: () = assert!(core::mem::size_of::<abi::ShapesTupleZero>() == 1);

// Roc lays out I128, U128 and Dec 16-aligned on every target, including 32-bit
// Arm, where Rust aligns i128 and u128 to 8.
const _: () = assert!(core::mem::size_of::<abi::ShapesWideRetRecord>() == 64);
const _: () = assert!(core::mem::align_of::<abi::ShapesWideRetRecord>() == 16);
const _: () = assert!(core::mem::offset_of!(abi::ShapesWideRetRecord, dec) == 16);
const _: () = assert!(core::mem::offset_of!(abi::ShapesWideRetRecord, wide) == 32);
const _: () = assert!(core::mem::offset_of!(abi::ShapesWideRetRecord, byte) == 48);
const _: () = assert!(core::mem::size_of::<abi::ShapesWideWrapperRetRecord>() == 32);
const _: () = assert!(core::mem::align_of::<abi::ShapesWideWrapperRetRecord>() == 16);
const _: () = assert!(core::mem::offset_of!(abi::ShapesWideWrapperRetRecord, wide) == 0);
const _: () = assert!(core::mem::offset_of!(abi::ShapesWideWrapperRetRecord, byte) == 16);
