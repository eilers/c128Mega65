// Trap handler: a bus error or a bad instruction stops here, with the cause on the
// serial port and in the bottom row of the On-Screen-Menu, on the whole screen so that
// the row shows whatever window was open. So does the watchdog's timer interrupt (fw/
// watchdog.c), marked "stuck": mepc is where the firmware was stuck. The reset button
// then restarts the firmware, however short the press (M2M_CSR_STOPPED).
#include "console.h"
#include "m2m_rv.h"

#define MCAUSE_MTI 0x80000007u   // machine timer interrupt

// The rows above the trap's: the firmware has more to say (fw/trapinfo.c)
__attribute__((weak)) void trap_info(uint32_t epc)
{
   (void)epc;
}

static int stopped;

static void __attribute__((interrupt("machine"), aligned(4))) trap_handler(void)
{
   uint32_t cause, epc, tval;
   asm volatile ("csrr %0, mcause" : "=r"(cause));
   asm volatile ("csrr %0, mepc" : "=r"(epc));
   asm volatile ("csrr %0, mtval" : "=r"(tval));

   // A trap in trap_info: the first one stays on the screen
   if (stopped)
      for (;;)
         ;
   stopped = 1;

   uart_puts("\ntrap: mcause ");
   uart_hex(cause, 8);
   uart_puts(" mepc ");
   uart_hex(epc, 8);
   uart_puts(" mtval ");
   uart_hex(tval, 8);
   uart_puts("\n");

   M2M_OSM_XY   = 0;
   M2M_OSM_DXDY = OSM_DX << 8 | OSM_DY;
   M2M_CSR      = M2M_CSR | M2M_CSR_OSM | M2M_CSR_STOPPED;
   osm_print(0, OSM_DY - 1, M2M_SA_COL_SEL, cause == MCAUSE_MTI ? "stuck" : "trap");
   osm_hex(6, OSM_DY - 1, M2M_SA_COL_SEL, cause, 8);
   osm_hex(15, OSM_DY - 1, M2M_SA_COL_SEL, epc, 8);
   osm_hex(24, OSM_DY - 1, M2M_SA_COL_SEL, tval, 8);
   trap_info(epc);
   for (;;)
      ;
}

void trap_init(void)
{
   asm volatile ("csrw mtvec, %0" :: "r"(trap_handler));
}
