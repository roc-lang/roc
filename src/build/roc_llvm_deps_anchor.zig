//! Symbol anchor for the cached `libroc_llvm_deps.so` shared library used by
//! Linux host-only `roc-debug` builds.
//!
//! Referencing each extern LLVM/LLD entry point that Roc calls causes LLD to
//! pull those definitions out of the bundled static `libLLVM*.a` / `liblld*.a`
//! archives once when building `libroc_llvm_deps.so` and export them in its
//! dynamic symbol table. Every subsequent `roc-debug` link then links dynamically
//! against `libroc_llvm_deps.so` instead of re-linking 368 MB of static C++
//! archives on every compiler edit.

extern fn LLVMAddAttributeAtIndex() void;
extern fn LLVMAddGlobal() void;
extern fn LLVMAliasGetAliasee() void;
extern fn LLVMArrayType2() void;
extern fn LLVMConstArray2() void;
extern fn LLVMContextCreate() void;
extern fn LLVMContextDispose() void;
extern fn LLVMCreateEnumAttribute() void;
extern fn LLVMCreateMemoryBufferWithContentsOfFile() void;
extern fn LLVMCreateMemoryBufferWithMemoryRange() void;
extern fn LLVMDeleteGlobal() void;
extern fn LLVMDisposeMemoryBuffer() void;
extern fn LLVMDisposeMessage() void;
extern fn LLVMDisposeModule() void;
extern fn LLVMDisposeTargetMachine() void;
extern fn LLVMGetDataLayoutStr() void;
extern fn LLVMGetDefaultTargetTriple() void;
extern fn LLVMGetEnumAttributeKindForName() void;
extern fn LLVMGetFirstFunction() void;
extern fn LLVMGetFirstGlobal() void;
extern fn LLVMGetFirstGlobalAlias() void;
extern fn LLVMGetLinkage() void;
extern fn LLVMGetModuleContext() void;
extern fn LLVMGetNamedFunction() void;
extern fn LLVMGetNamedGlobal() void;
extern fn LLVMGetNamedGlobalAlias() void;
extern fn LLVMGetNextFunction() void;
extern fn LLVMGetNextGlobal() void;
extern fn LLVMGetNextGlobalAlias() void;
extern fn LLVMGetTarget() void;
extern fn LLVMGetTargetFromTriple() void;
extern fn LLVMGetValueName2() void;
extern fn LLVMIsDeclaration() void;
extern fn LLVMLinkModules2() void;
extern fn LLVMParseBitcode() void;
extern fn LLVMParseBitcode2() void;
extern fn LLVMParseBitcodeInContext2() void;
extern fn LLVMPointerTypeInContext() void;
extern fn LLVMRemoveEnumAttributeAtIndex() void;
extern fn LLVMRemoveStringAttributeAtIndex() void;
extern fn LLVMReplaceAllUsesWith() void;
extern fn LLVMSetDataLayout() void;
extern fn LLVMSetInitializer() void;
extern fn LLVMSetLinkage() void;
extern fn LLVMSetSection() void;
extern fn LLVMSetTarget() void;
extern fn LLVMSetVisibility() void;
extern fn LLVMVerifyModule() void;
extern fn ZigLLDFreeDiagnostics() void;
extern fn ZigLLDLinkCOFF() void;
extern fn ZigLLDLinkELF() void;
extern fn ZigLLDLinkMachO() void;
extern fn ZigLLDLinkWasm() void;
extern fn ZigLLVMCreateTargetMachine() void;
extern fn ZigLLVMEnableBranchTargetEnforcement() void;
extern fn ZigLLVMFreeEmittedObject() void;
extern fn ZigLLVMInitializeAllTargets() void;
extern fn ZigLLVMRunGlobalDCE() void;
extern fn ZigLLVMSetMemoryIntrinsicStoreLimit() void;
extern fn ZigLLVMTargetMachineEmitObjectToMemory() void;
extern fn ZigLLVMTargetMachineEmitToFile() void;
extern fn ZigLLVMWriteArchiveFlattened() void;
extern fn ZigLLVMWriteImportLibrary() void;

/// Exported table rooting every LLVM/LLD C ABI symbol Roc links against.
export const roc_llvm_deps_anchors = [_]*const anyopaque{
    @ptrCast(&LLVMAddAttributeAtIndex),
    @ptrCast(&LLVMAddGlobal),
    @ptrCast(&LLVMAliasGetAliasee),
    @ptrCast(&LLVMArrayType2),
    @ptrCast(&LLVMConstArray2),
    @ptrCast(&LLVMContextCreate),
    @ptrCast(&LLVMContextDispose),
    @ptrCast(&LLVMCreateEnumAttribute),
    @ptrCast(&LLVMCreateMemoryBufferWithContentsOfFile),
    @ptrCast(&LLVMCreateMemoryBufferWithMemoryRange),
    @ptrCast(&LLVMDeleteGlobal),
    @ptrCast(&LLVMDisposeMemoryBuffer),
    @ptrCast(&LLVMDisposeMessage),
    @ptrCast(&LLVMDisposeModule),
    @ptrCast(&LLVMDisposeTargetMachine),
    @ptrCast(&LLVMGetDataLayoutStr),
    @ptrCast(&LLVMGetDefaultTargetTriple),
    @ptrCast(&LLVMGetEnumAttributeKindForName),
    @ptrCast(&LLVMGetFirstFunction),
    @ptrCast(&LLVMGetFirstGlobal),
    @ptrCast(&LLVMGetFirstGlobalAlias),
    @ptrCast(&LLVMGetLinkage),
    @ptrCast(&LLVMGetModuleContext),
    @ptrCast(&LLVMGetNamedFunction),
    @ptrCast(&LLVMGetNamedGlobal),
    @ptrCast(&LLVMGetNamedGlobalAlias),
    @ptrCast(&LLVMGetNextFunction),
    @ptrCast(&LLVMGetNextGlobal),
    @ptrCast(&LLVMGetNextGlobalAlias),
    @ptrCast(&LLVMGetTarget),
    @ptrCast(&LLVMGetTargetFromTriple),
    @ptrCast(&LLVMGetValueName2),
    @ptrCast(&LLVMIsDeclaration),
    @ptrCast(&LLVMLinkModules2),
    @ptrCast(&LLVMParseBitcode),
    @ptrCast(&LLVMParseBitcode2),
    @ptrCast(&LLVMParseBitcodeInContext2),
    @ptrCast(&LLVMPointerTypeInContext),
    @ptrCast(&LLVMRemoveEnumAttributeAtIndex),
    @ptrCast(&LLVMRemoveStringAttributeAtIndex),
    @ptrCast(&LLVMReplaceAllUsesWith),
    @ptrCast(&LLVMSetDataLayout),
    @ptrCast(&LLVMSetInitializer),
    @ptrCast(&LLVMSetLinkage),
    @ptrCast(&LLVMSetSection),
    @ptrCast(&LLVMSetTarget),
    @ptrCast(&LLVMSetVisibility),
    @ptrCast(&LLVMVerifyModule),
    @ptrCast(&ZigLLDFreeDiagnostics),
    @ptrCast(&ZigLLDLinkCOFF),
    @ptrCast(&ZigLLDLinkELF),
    @ptrCast(&ZigLLDLinkMachO),
    @ptrCast(&ZigLLDLinkWasm),
    @ptrCast(&ZigLLVMCreateTargetMachine),
    @ptrCast(&ZigLLVMEnableBranchTargetEnforcement),
    @ptrCast(&ZigLLVMFreeEmittedObject),
    @ptrCast(&ZigLLVMInitializeAllTargets),
    @ptrCast(&ZigLLVMRunGlobalDCE),
    @ptrCast(&ZigLLVMSetMemoryIntrinsicStoreLimit),
    @ptrCast(&ZigLLVMTargetMachineEmitObjectToMemory),
    @ptrCast(&ZigLLVMTargetMachineEmitToFile),
    @ptrCast(&ZigLLVMWriteArchiveFlattened),
    @ptrCast(&ZigLLVMWriteImportLibrary),
};
