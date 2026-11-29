// The boot cartridge, device C_DEV_BOOTCART (bootcart.vhd): a ROM the C128 finds in place of
// the slot or the .crt for one run, as the Ultimate's boot cartridge (net/rest_runners.c).
#pragma once

void bootcart_arm(int c128);    // its image (bootcart/), then the next C128 reset brings it
void bootcart_disarm(void);     // off now, and not at the next reset
int  bootcart_on(void);         // the C128 sees it, until its program writes $40 to $DFFF
