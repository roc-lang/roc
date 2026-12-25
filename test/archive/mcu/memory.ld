/* Stands in for the linker script of a microcontroller platform. Sections with
   different permissions start on their own page, because QEMU user-mode emulation
   maps the executable like an operating system would. */
ENTRY(_start)
MEMORY {
    FLASH (rx) : ORIGIN = 0x10000000, LENGTH = 1M
    RAM (rw) : ORIGIN = 0x20000000, LENGTH = 256K
}
SECTIONS {
    .text : {
        roc_mcu_flash_start = .;
        *(.text .text.*)
        roc_mcu_flash_end = .;
    } > FLASH
    .rodata : ALIGN(4K) { *(.rodata .rodata.* .srodata .srodata.*) } > FLASH
    .ARM.extab : { *(.ARM.extab .ARM.extab.*) } > FLASH
    .ARM.exidx : { *(.ARM.exidx .ARM.exidx.*) } > FLASH
    .data : {
        roc_mcu_ram_start = .;
        *(.data .data.* .sdata .sdata.*)
    } > RAM
    .bss : {
        *(.bss .bss.* .sbss .sbss.* COMMON)
        roc_mcu_ram_end = .;
    } > RAM
}
