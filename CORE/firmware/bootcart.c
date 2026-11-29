// The boot cartridge, device C_DEV_BOOTCART (bootcart.vhd).
#include "bootcart.h"
#include "bootcart/bootcart_img.h"
#include "m2m_rv.h"

#define BOOT_DEVICE 0x0110
#define W_CTL       0x400              // W: bit 0 arm, bit 1 C128 mode, bit 2 disarm
#define CTL_ARM     1                  // R: bit 0 armed, bit 1 on, bit 2 its run
#define CTL_C128    2
#define CTL_DISARM  4
#define ST_ON       2

static volatile uint16_t *dev(void)
{
   M2M_RAMROM_DEV = BOOT_DEVICE;
   return M2M_DEV16;
}

void bootcart_arm(int c128)
{
   const uint8_t *img = c128 ? bootcrt128 : bootcrt64;
   volatile uint16_t *d = dev();
   for (int i = 0; i < (int)sizeof bootcrt64; i++)
      d[i] = img[i];
   d[W_CTL] = CTL_ARM | (c128 ? CTL_C128 : 0);
}

void bootcart_disarm(void)
{
   dev()[W_CTL] = CTL_DISARM;
}

int bootcart_on(void)
{
   return (dev()[W_CTL] & ST_ON) != 0;
}
