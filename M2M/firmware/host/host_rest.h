// test_http's fakes of the firmware around the REST routes (host_rest.c)
#pragma once
#include <stdint.h>

extern uint8_t c128_mem[65536];
extern uint8_t vdc_ram[65536], vdc_regs[40];
extern int     vdc_reads;
extern int     dma_held_v, dma_z80_v, dma_polls, dma_jobs, dma_stops, z80_cpm;
extern int     menu_buttons, menu_open, reboots, net_applies, func_size, c128_resets, rom_under_z80;
extern uint16_t *sys_rom;
extern uint16_t input_dev[16];     // the input device's words (input.c)
extern uint32_t csr_reg;           // M2M_CSR
extern uint32_t host_heap_free;    // what heap_free says
extern uint8_t settings[64][8];   // the menu's bits by group and item
int            drive_is_on(int d);         // its Drive enabled
void           drive_set(int d, int on);
extern char    reu_path[256];

// The drives: an image (a card path), write protect, type (0 D64, 1 D71, 2 D81), the internal
// floppy (its drive, or -1), hold, remaps; a 1541/1571 acts out a disk change over polls
extern int     drv_mounted[2], drv_ro[2], drv_type[2], drv_held[2], mounts, remaps;
extern char    drv_card[2][256];
// The drives' ROM library (boot1.rom's six banks, a byte a word) and reloads; the cartridge device and its loads
extern uint16_t *drive_rom, *crt_mem;
extern int     rom_reloads[2], crt_loads, crt_parsed;
extern char    crt_shown[256];
// The C128: a reset (taken after polls), the Z80's moment, BASIC in C128 or C64 mode at READY,
// the keyboard buffer typed into it; boot_never: BASIC never comes, nor the boot cartridge's
// program; c64_cart: it boots C64
extern int     c128_basic, c128_c64, boot_never, c64_cart, typed_run;
extern char    typed[64];
// The boot cartridge (bootcart.c): armed (C128 mode), seen by the C128 (C128 mode)
extern int     boot_armed, boot_arm128, boot_on_v, boot_128;

void host_rest_init(void);
void c128_settle(void);
int  host_rest_card(const char *img);   // the card: a FAT image
