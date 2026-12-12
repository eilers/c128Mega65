// What the trap screen (lib/trap.c) shows above the trap's row, and sends to the serial
// port: the firmware and the core, the menu's settings, the instruction at mepc as HyperRAM
// holds it now, and whether the firmware's image there is still the one that was built.
#include "trapinfo.h"
#include "cfg.h"
#include "console.h"
#include "crc32.h"
#include "fmt.h"
#include "fw_image.h"
#include "m2m_rv.h"
#include "config_ids.h"
#include "version.h"

#define SYS_BOARD 0x0040u            // qnice_wrapper.vhd's C_SYS_BOARD: the board's name
#define DMEM_BASE 0x80000000u
#define DMEM_END  0x80020000u

// neorv32.ld: .data's copy ends the image, but for its CRC (tools/fw_crc.py)
extern const uint8_t __crt0_copy_data_src_begin[], __crt0_copy_data_dst_begin[],
                     __crt0_copy_data_dst_end[];
#define IMAGE_SIZE ((((uint32_t)__crt0_copy_data_src_begin - M2M_FW_BASE + \
                      (uint32_t)(__crt0_copy_data_dst_end - __crt0_copy_data_dst_begin)) + 3) & ~3u)

// The image in HyperRAM is the one that was built
static int image_ok(void)
{
   uint32_t crc = 0, size = IMAGE_SIZE;
   for (uint32_t i = 0; i < size; i += 4) {
      uint32_t w = *(volatile uint32_t *)(M2M_FW_BASE + i);
      crc = crc32_update(crc, &w, 4);
   }
   uint32_t magic = FW_MAGIC;
   crc = crc32_update(crc, &magic, 4);
   return crc == *(volatile uint32_t *)(M2M_FW_BASE + size);
}

static void row(int y, const char *s)
{
   osm_printn(0, OSM_DY - 1 - y, M2M_SA_COL_SEL, s, OSM_DX);
   uart_puts(s);
   uart_puts("\n");
}

void trap_info(uint32_t epc)
{
   static char line[OSM_DX + 1], name[24], board[16];
   int n = 0;

   fmt_snprintf(line, sizeof line, "fw %s for %s, hw %u", FW_VERSION, CORE_VERSION,
                (unsigned)M2M_RV_HW_VERSION);
   row(5, line);

   // The core's own words, from config.vhd and the board's name in the bitstream
   cfg_str(CFG_CORENAME, name, sizeof name);
   for (; n < (int)sizeof board - 1; n++) {
      uint16_t c = sysinfo_get(SYS_BOARD, n);
      if (c == 0)
         break;
      board[n] = (char)c;
   }
   board[n] = 0;
   fmt_snprintf(line, sizeof line, "core %s, %s", name, board);
   row(4, line);

   // Every menu item's bit (M2M_CONTROL_M): CORE/scripts/trap_menu.py names them
   for (int i = 0; i < 2; i++) {
      fmt_snprintf(line, sizeof line, "menu %08X %08X %08X %08X",
                   (unsigned)M2M_CONTROL_M(4 * i), (unsigned)M2M_CONTROL_M(4 * i + 1),
                   (unsigned)M2M_CONTROL_M(4 * i + 2), (unsigned)M2M_CONTROL_M(4 * i + 3));
      row(3 - i, line);
   }

   // A changed image is damage in HyperRAM; an unchanged one was read wrongly, or the
   // fault is elsewhere
   const char *code = image_ok() ? ", image ok" : ", image changed";
   epc &= ~1u;
   if ((epc >= M2M_FW_BASE && epc < M2M_FW_END - 2) || (epc >= DMEM_BASE && epc < DMEM_END - 2))
      fmt_snprintf(line, sizeof line, "code %08X%s", (unsigned)(*(volatile uint16_t *)epc |
                   (uint32_t)*(volatile uint16_t *)(epc + 2) << 16), code);
   else
      fmt_snprintf(line, sizeof line, "code --------%s", code);
   row(1, line);
}
