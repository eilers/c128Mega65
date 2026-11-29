// The REST API's runners routes: the Ultimate's software/api/route_runners.cc at 4b00732 on
// the C128.
//
// load_prg and run_prg: the Ultimate's dma_load. A boot cartridge (bootcart.c) comes with a
// reset in place of the slot or the .crt and has the machine before BASIC: no KERNAL boot
// from drive 8, no serial traffic while the firmware stops the CPU for its polls. A program
// for $0801 runs in C64 mode: the cartridge is an 8K one (EXROM low), the port of the
// Ultimate's bootcrt.tas (bootcart/bootcrt64.s); its runcode and name go to $0172 first. Any
// other runs in C128 mode: the cartridge is an external function ROM (bootcart/bootcrt128.s),
// which PHOENIX calls after BASIC's start. Then the handshake in $02: the firmware's $40 (C64:
// 100 ms after the reset; C128: once the ROM has written $80), the cartridge's $01, polled
// every 25 ms up to 60 times, then with the CPU held the program, the pointers the Ultimate's
// loader sets (the mode's; in C128 mode also the lines relinked and RUN in the keyboard
// buffer) and $02 = 0. The cartridge turns itself off ($40 to $DFFF) and runs or loads the
// program; the slot and the .crt stay off until the next reset, as on the Ultimate. A
// program's .cfg (or .usr) next to it is loaded first, as on the Ultimate. 423 if the
// handshake doesn't come (a reset without the cartridge then), at once while the Z80 runs.
//
// run_crt: the .crt into the virtual cartridge, as the menu's CRT: line (the cartridge's
// source becomes the .crt, main.vhd resets the C128 into it); an upload goes straight into
// the cartridge's memory. sidplay: no player here (501); modplay: the U2's answer without a
// sampler.
//
// The menu's Run of a disk (runner_disk) takes the same steps: the disk's .cfg, the reset,
// the cartridge. A boot sector in drive 8: a plain reset, the C128's KERNAL boots it. A first
// program for $1C01, or a boot sector in another drive: the C128 ROM with RUN"*" (or BOOT) in
// the keyboard buffer. Any other disk, or when asked: the C64 cartridge's real load, LOAD"*"
// on the screen with Return and RUN in the keyboard buffer (runcode $C3).
// Ported from the 1541 Ultimate firmware (github.com/GideonZ/1541ultimate), Copyright
// Gideon Zweijtzer and contributors, GPL v3 as this core; changed for c128Mega65 in 2026.
#include <string.h>
#include <strings.h>
#include "bootcart.h"
#include "c128dma.h"
#include "config_ids.h"
#include "core.h"
#include "diskimg.h"
#include "drives.h"
#include "fmt.h"
#include "heap.h"
#include "m2m_rv.h"
#include "net.h"
#include "rest_priv.h"
#include "roms.h"
#include "runners.h"
#include "stores.h"
#include "uci.h"

#define CRT_DEVICE   0x0106            // C_DEV_CRT; its CSR $020: the largest .crt, in 64 KB
#define CRT_MAX_HI   0x020
#define READY_LIMIT  10000             // ms for a reset, or the C128 ROM after BASIC's start
#define GO_MS        100               // the Ultimate's wait before the C64 cartridge's go-on
#define SHAKE_MS     25                // its polls of the handshake, and how many
#define SHAKE_TRIES  60
#define KILL_LIMIT   5000              // ms for the cartridge to turn itself off (restoreCart)

// The C64 cartridge's runcode (the Ultimate's c64.h)
#define RUNCODE_LOAD 0x01
#define RUNCODE_RUN  0x02
#define RUNCODE_REAL 0x40              // BASIC loads it from the drive
#define RUNCODE_MOUNT 0x80

enum { MODE_C128, MODE_C64 };
enum { R_DRIVE, R_Z80, R_PREP, R_RESET, R_WAIT, R_SHAKE, R_LOAD, R_KILL };
enum { DISK_NONE, DISK_KEYS, DISK_BOOTS };   // a disk's start: keys at READY, or the KERNAL boots it

// A request's runner: what it loads, how far it is, and the pokes after the program
typedef struct {
   int      mode, at, tries, npokes, poke;
   int      disk;
   uint32_t t;                         // the last poll of the handshake
   uint16_t load, end;
   int      len;
   uint8_t *prg;                       // the program's bytes after its load address
   int      nparams;
   uint8_t  params[3 + 16];            // C64: runcode, device, name length, name ($0172 on)
   struct { uint16_t addr; uint8_t len, d[12]; } pokes[12];
   uint8_t  scratch[8];
} runner_t;

static runner_t *runners;               // a connection's, in HyperRAM; the last one the menu's
static rest_t   *local;                 // the menu's runner: a request without a connection
static int       local_busy, local_ss;

static runner_t *runner_of(rest_t *r)
{
   if (!runners)
      runners = heap_alloc((HTTP_CLIENTS + 1) * sizeof *runners);
   return &runners[r->req->slot];
}

static void poke(runner_t *u, uint16_t addr, const char *d, int len)
{
   u->pokes[u->npokes].addr = addr;
   u->pokes[u->npokes].len  = len;
   memcpy(u->pokes[u->npokes].d, d, len);
   u->npokes++;
}

// --- the program --------------------------------------------------------------------------

// The C64 cartridge's runner's LINKPRG (C64 $A533; BASIC 7's is the same): each line's link
// to the byte after its end, from the start of BASIC's text, while a link's high byte isn't 0
static void relink(runner_t *u, uint16_t txttab)
{
   int p = txttab - u->load;
   while (p >= 0 && p + 5 < u->len && u->prg[p + 1]) {
      int y = 5;
      while (p + y < u->len && u->prg[p + y])
         y++;
      if (p + y >= u->len)
         return;
      int next = p + y + 1;
      uint16_t a = u->load + next;
      u->prg[p]     = a & 0xFF;
      u->prg[p + 1] = a >> 8;
      p = next;
   }
}

// The name the C64 cartridge prints, as the Ultimate makes it (format_bootcrt_display_name,
// CbmFileName, fat_to_petscii): a long path as "..." and its last 13 characters, a .prg,
// .usr, .rel, .seq or .cvt cut, upper case, {hex} for a byte, 16 at most
static int shown_name(const char *name, uint8_t *pet)
{
   static const char *const cut_ext[] = { "prg", "usr", "rel", "seq", "cvt" };
   char t[17];
   int len = strlen(name);
   if (len > 16 && (strchr(name, '/') || strchr(name, '\\'))) {
      memcpy(t, "...", 3);
      memcpy(t + 3, name + len - 13, 14);
      name = t;
      len = 16;
   }
   int max = len;
   const char *dot = strrchr(name, '.');
   for (int e = 0; dot && e < 5; e++)
      if (strlen(dot + 1) >= 3 && !strncasecmp(dot + 1, cut_ext[e], 3)) {
         for (int j = len - 1; j >= len - 4 && j >= 0; j--)
            if (name[j] == '.') {
               max = j;
               break;
            }
         break;
      }
   int n = 0, esc = 0;
   for (int k = 0; k < max && name[k] && n < 16; ) {
      char c = name[k];
      if (c == '{') {
         esc = 1;
         k++;
      }
      if (esc) {
         static const char hex[] = "0123456789abcdef";
         const char *h = k < max && name[k] ? strchr(hex, name[k] | 0x20) : NULL;
         const char *l = k + 1 < max && name[k + 1] ? strchr(hex, name[k + 1] | 0x20) : NULL;
         if (k >= max || !name[k] || k + 1 >= max || !name[k + 1])
            break;
         if (h && l) {
            pet[n++] = (h - hex) << 4 | (l - hex);
            k += 2;
         } else
            esc = 0;
      } else if (c == '}') {
         esc = 0;
         k++;
      } else {
         pet[n++] = c >= 'a' && c <= 'z' ? c - 0x20 : c;
         k++;
      }
   }
   return n;
}

// The C64 cartridge's parameters, at $0172 before the reset
static void params(runner_t *u, uint8_t runcode, int device, const uint8_t *name, int n)
{
   u->params[0] = runcode;
   u->params[1] = device;
   u->params[2] = n;
   memcpy(u->params + 3, name, n);
   u->nparams = 3 + n;
}

// The program in r->up (n bytes, from its load address on; a P00's header skipped by
// name), the mode, and the pointers and keys to set after it
static void prepare(rest_t *r, const char *name, int n, int run)
{
   runner_t *u = runner_of(r);
   uint8_t *data = r->up, pet[16];
   const char *dot = name ? strrchr(name, '.') : NULL;
   memset(u, 0, sizeof *u);
   int npet = shown_name(name ? name : "", pet);
   // A P00..P99: its 26-byte header first (the Ultimate's x00_skip_header), its name shown
   if (dot && (dot[1] | 0x20) == 'p' && dot[2] >= '0' && dot[2] <= '9' && dot[3] >= '0' &&
       dot[3] <= '9' && !dot[4] && n >= 26 && !memcmp(data, "C64File", 8)) {
      for (npet = 0; npet < 16 && data[8 + npet]; npet++)
         pet[npet] = data[8 + npet];
      data += 26;
      n -= 26;
   }
   u->len = -1;                                   // fewer than 2 bytes: nothing to load
   if (n >= 2) {
      u->load = data[0] | data[1] << 8;
      u->len  = n - 2;
      if (u->len > 65536 - u->load)
         u->len = 65536 - u->load;                 // as the Ultimate: never past $FFFF
      u->prg  = data + 2;
      u->end  = u->load + u->len;
   }
   u->mode = u->len >= 0 && u->load == 0x0801 ? MODE_C64 : MODE_C128;

   char e[2] = { u->end & 0xFF, u->end >> 8 };
   if (u->len >= 0) {
      if (u->mode == MODE_C64) {
         char three[6] = { e[0], e[1], e[0], e[1], e[0], e[1] };
         poke(u, 0x002D, three, 6);                // VARTAB, ARYTAB, STREND
         poke(u, 0x0035, "\x00\xA0", 2);           // FRESPC
      } else {
         relink(u, 0x1C01);
         poke(u, 0x1210, e, 2);                    // TEXT_TOP
      }
      poke(u, 0x00AE, e, 2);                       // the load's end
      poke(u, 0x0090, "\x40", 1);                  // its status: end of file
   }
   poke(u, 0x00BA, "\x08", 1);                     // the device the loader prints
   if (u->mode == MODE_C64)
      params(u, RUNCODE_LOAD | (run ? RUNCODE_RUN : 0), 8, pet, npet);
   else if (run) {
      poke(u, 0x034A, "RUN\r", 4);
      poke(u, 0x00D0, "\x04", 1);
   }
}

// A disk in the drive of bus id: its mode, and the keys for BASIC's READY
static void prepare_disk(rest_t *r, int id, int boot, int load, int c64)
{
   runner_t *u = runner_of(r);
   char keys[16];
   memset(u, 0, sizeof *u);
   u->len = -1;
   u->disk = DISK_KEYS;
   if (c64 || (!boot && load != 0x1C01 && load != 0x4001)) {
      u->mode = MODE_C64;
      params(u, RUNCODE_MOUNT | RUNCODE_REAL | RUNCODE_LOAD | RUNCODE_RUN, id, (const uint8_t *)"*", 1);
      return;
   }
   u->mode = MODE_C128;
   if (boot && id == 8) {
      u->disk = DISK_BOOTS;
      return;
   }
   // The keyboard buffer holds 10: RUN as R, shifted U from device 10 on
   char n = boot ? fmt_snprintf(keys, sizeof keys, "BOOT U%d\r", id) :
            id == 8 ? fmt_snprintf(keys, sizeof keys, "RUN\"*\"\r") :
            fmt_snprintf(keys, sizeof keys, "%s\"*\",U%d\r", id < 10 ? "RUN" : "R\xD5", id);
   poke(u, 0x034A, keys, n);
   poke(u, 0x00D0, &n, 1);
}

// --- the steps ----------------------------------------------------------------------------

// A DMA job of the runner's: 1 once it's over; *ok whether it went through
static int dma(rest_t *r, int *ok)
{
   if (!job_step(r))
      return 0;
   *ok = r->job.pos == r->job.len;
   return 1;
}

static void dma_start_soft(rest_t *r, uint16_t addr, int len, int write, uint8_t *buf)
{
   job_begin(r, addr, len, write, buf);
   r->job.soft = 1;
}

static void answer(rest_t *r, int ss)
{
   dma_keep(0);
   if (r == local)
      local_ss = ss;
   else
      subsys_response(r, ss);
}

// No handshake: a reset without the cartridge (the Ultimate's init_cartridge), and 423
static void fail(rest_t *r)
{
   bootcart_disarm();
   uci_reboot();
   answer(r, SS_NO_LOCK);
}

// With the CPU held: the C64 cartridge's parameters, then the reset
static void begin(rest_t *r)
{
   runner_t *u = runner_of(r);
   r->phase = R_PREP;
   dma_keep(1);
   dma_start_soft(r, 0x0172, u->nparams, 1, u->params);
}

static void write_flag(rest_t *r, uint8_t v)
{
   runner_t *u = runner_of(r);
   u->scratch[4] = v;
   dma_start_soft(r, 0x0002, 1, 1, u->scratch + 4);
}

static int run_step(rest_t *r)
{
   runner_t *u = runner_of(r);
   uint32_t now = net_millis();
   int ok;

   switch (r->phase) {
   // A 1541 or 1571 acts out a disk change after a mount, begun long before the menu has
   // closed: the reset waits until it is over, or the KERNAL's boot finds no disk
   case R_DRIVE:
   case R_Z80:                                     // out of CP/M: a reset, then the 8502's turn
      if (now - r->t0 > READY_LIMIT) {
         answer(r, SS_NO_LOCK);
         return 1;
      }
      if (r->phase == R_DRIVE) {
         if (!drives_ready())
            return 0;
         if (dma_z80()) {
            uci_reboot();
            r->phase = R_Z80;
            r->t0 = now;
            return 0;
         }
      } else if (dma_z80())
         return 0;
      else if (u->disk == DISK_BOOTS) {
         answer(r, SS_OK);
         return 1;
      }
      begin(r);
      return 0;

   case R_PREP:                                    // the parameters written, CPU held
      if (!dma(r, &ok))
         return 0;
      if (!ok) {
         answer(r, SS_NO_LOCK);
         return 1;
      }
      if (u->disk != DISK_BOOTS)
         bootcart_arm(u->mode == MODE_C128);
      uci_reboot();                                // the hold ends with the reset
      r->phase = R_RESET;
      r->t0 = now;
      return 0;

   case R_RESET:
      if (now - r->t0 > READY_LIMIT) {
         fail(r);
         return 1;
      }
      if (dma_held())                              // still held: the reset is yet to come
         return 0;
      dma_keep(0);
      if (u->disk == DISK_BOOTS) {
         answer(r, SS_OK);
         return 1;
      }
      r->phase = R_WAIT;
      r->t0 = u->t = now;
      u->at = -1;
      return 0;

   // R_WAIT: C64, the go-on 100 ms after the reset; C128, the ROM's $80 polled, then the
   // go-on. R_SHAKE: the cartridge's $01 polled.
   case R_WAIT:
   case R_SHAKE:
      if (u->at < 0) {
         if (r->phase == R_WAIT && u->mode == MODE_C64) {
            if (now - u->t < GO_MS)
               return 0;
            u->at = 1;
            write_flag(r, 0x40);
         } else {
            if (now - u->t < SHAKE_MS)
               return 0;
            u->at = 0;
            dma_start_soft(r, 0x0002, 1, 0, u->scratch);
         }
      }
      if (!dma(r, &ok))
         return 0;
      int was = u->at;
      u->at = -1;
      u->t = now;
      if (was == 1 && ok) {                        // the go-on is there
         if (u->mode == MODE_C64 && (u->params[0] & RUNCODE_REAL)) {
            r->phase = R_KILL;                     // BASIC loads it: no DMA
            r->t0 = now;
         } else {
            r->phase = R_SHAKE;
            u->tries = 0;
         }
         return 0;
      }
      if (r->phase == R_WAIT) {
         if (ok && was == 0 && u->scratch[0] == 0x80) {
            u->at = 1;
            write_flag(r, 0x40);
         } else if (now - r->t0 > READY_LIMIT) {
            fail(r);
            return 1;
         }
         return 0;
      }
      if (ok && u->scratch[0] == 0x01) {           // DMA now: the program, CPU held
         dma_keep(1);
         r->phase = R_LOAD;
         u->poke = -1;
         dma_start_soft(r, u->load, u->len > 0 ? u->len : 0, 1, u->prg);
         return 0;
      }
      if (++u->tries >= SHAKE_TRIES) {
         fail(r);
         return 1;
      }
      return 0;

   case R_LOAD:                                    // the program, the pokes, then $02 = 0
      if (!dma(r, &ok))
         return 0;
      if (!ok) {
         fail(r);
         return 1;
      }
      if (++u->poke < u->npokes) {
         dma_start_soft(r, u->pokes[u->poke].addr, u->pokes[u->poke].len, 1, u->pokes[u->poke].d);
         return 0;
      }
      if (u->poke == u->npokes) {
         write_flag(r, 0);
         return 0;
      }
      dma_keep(0);
      r->phase = R_KILL;
      r->t0 = now;
      return 0;

   case R_KILL:                                    // the cartridge turns itself off
      if (!bootcart_on()) {
         answer(r, SS_OK);
         return 1;
      }
      if (now - r->t0 > KILL_LIMIT) {              // the Ultimate's restoreCart: a reset then
         bootcart_disarm();
         uci_reboot();
         answer(r, SS_OK);
         return 1;
      }
      return 0;
   }
   return 1;
}

// Cut off mid-run: no boot cartridge left behind, and none in the C128
static void run_cancel(rest_t *r)
{
   job_cancel(r);
   dma_keep(0);
   if (r->phase >= R_RESET) {
      int on = bootcart_on();
      bootcart_disarm();
      if (on)
         uci_reboot();
   }
}

// The Ultimate's start_prg: the program's .cfg, or its .usr, first; then the runner
static void start_prg(rest_t *r, const char *name, int n, int run)
{
   if (dma_z80()) {
      answer(r, SS_NO_LOCK);
      return;
   }
   prepare(r, name, n, run);
   begin(r);
   if (r == local)
      local_busy = 1;
   else
      rest_pending(r, run_step, run_cancel);
}

static void put_prg(rest_t *r, int run)
{
   char card[UCI_PATH_MAX];
   const char *c, *file = arg(r, "file");
   FIL f;
   UINT got;
   if (!(c = uci_card_path(file, card)) || f_open(&f, c, FA_READ) != FR_OK) {
      subsys_response(r, SS_CANNOT_OPEN_FILE);
      return;
   }
   if (!r->up)
      r->up = heap_alloc(UPLOAD_MAX + 1);
   FRESULT res = f_read(&f, r->up, UPLOAD_MAX, &got);
   f_close(&f);
   if (res != FR_OK) {
      subsys_response(r, SS_CANNOT_OPEN_FILE);
      return;
   }
   stores_associated(c, 1);
   start_prg(r, file, got, run);                 // the name as the REST call gave it
}

static void post_prg(rest_t *r, int run)
{
   if (!r->up_parts) {
      subsys_response(r, SS_CANNOT_OPEN_FILE);   // the Ultimate's start_prg of no file
      return;
   }
   start_prg(r, r->up_name, r->up_len, run);
}

// The menu's request, stepped from the main loop: 0 while another one runs
static int local_free(void)
{
   if (local_busy)
      return 0;
   if (!local) {
      local = heap_alloc(sizeof *local);
      local->req = heap_alloc(sizeof *local->req);
      local->req->slot = HTTP_CLIENTS;
      local->up = heap_alloc(UPLOAD_MAX + 1);
   }
   return 1;
}

// The menu's: PUT run_prg's file
int runner_prg(const char *card, int run)
{
   FIL f;
   UINT got;
   if (!local_free())
      return SS_NO_LOCK;
   if (f_open(&f, card, FA_READ) != FR_OK)
      return SS_CANNOT_OPEN_FILE;
   FRESULT res = f_read(&f, local->up, UPLOAD_MAX, &got);
   f_close(&f);
   if (res != FR_OK)
      return SS_CANNOT_OPEN_FILE;
   stores_associated(card, 1);
   local_ss = SS_OK;
   const char *name = strrchr(card, '/');
   start_prg(local, name ? name + 1 : card, got, run);   // the file's name, as the menu's
   return local_ss;
}

// The .cfg may move the drive: the image's path is taken first, the drive's ID after
int runner_disk(int d, int c64)
{
   char path[UCI_PATH_MAX];
   int boot, load;
   if (!local_free())
      return SS_NO_LOCK;
   if (!drive_mounted(d))
      return SS_CANNOT_OPEN_FILE;
   fmt_snprintf(path, sizeof path, "%s", drive_path(d));
   if (diskimg_start(path, drive_image_type(d), &boot, &load))
      return SS_CANNOT_OPEN_FILE;
   stores_associated(path, 0);
   prepare_disk(local, stores_drive_id(d), boot, load, c64);
   local->phase = R_DRIVE;
   local->t0 = net_millis();
   local_busy = 1;
   return SS_OK;
}

int runner_poll(void)
{
   if (!local_busy || !run_step(local))
      return -1;
   local_busy = 0;
   return local_ss;
}

// --- for the menu: once it has closed -----------------------------------------------------

int runner_pending;
static struct { int what, d, flag; const char *card; } later;   // what: 1 a program, 2 a disk

static void later_failed(int disk)
{
   shell_open_menu();
   shell_message(disk ? "The disk could not be started:\nBASIC did not come up. A cartridge\n"
                        "or another drive's boot disk may be\nin the way." :
                 "The program could not be started:\nBASIC did not come up. A cartridge,\n"
                 "a boot disk or CP/M may be in the way.");
}

void runner_later_prg(const char *card, int run)
{
   later.what = 1;
   later.card = card;
   later.flag = run;
   runner_pending = 1;
}

void runner_later_disk(int d, int c64)
{
   later.what = 2;
   later.d = d;
   later.flag = c64;
   runner_pending = 1;
}

void runner_later(void)
{
   static int disk;
   if (later.what) {
      if (!shell_closed())
         return;
      disk = later.what == 2;
      later.what = 0;
      if (disk ? runner_disk(later.d, later.flag) : runner_prg(later.card, later.flag)) {
         runner_pending = 0;
         later_failed(disk);
      }
      return;
   }
   int ss = runner_poll();
   if (ss < 0)
      return;
   runner_pending = 0;
   if (ss)
      later_failed(disk);
}

static void put_load_prg(rest_t *r) { put_prg(r, 0); }
static void put_run_prg(rest_t *r) { put_prg(r, 1); }
static void post_load_prg(rest_t *r) { post_prg(r, 0); }
static void post_run_prg(rest_t *r) { post_prg(r, 1); }

// --- run_crt ------------------------------------------------------------------------------

// The CRT:%s item's number among the manually loaded ones
static int crt_item(void)
{
   for (int k = 0; k < crtrom_count(); k++)
      if (crtrom_dev(k) == CRT_DEVICE)
         return k;
   return -1;
}

// The menu's ways: its source the .crt (core.c), then the file; main.vhd resets the C128
static int crt_answer(int err)
{
   if (!err)
      return SS_OK;
   return err == 1 ? SS_ROM_IMAGE_TOO_LARGE : SS_ERROR_IN_FILE_FORMAT;
}

int runner_crt(const char *card, const char **msg)
{
   FILINFO fi;
   int k = crt_item();
   *msg = NULL;
   if (k < 0)
      return SS_SUBSYS_NOT_PRESENT;
   if (!card || f_stat(card, &fi) != FR_OK || (fi.fattrib & AM_DIR))
      return SS_CANNOT_OPEN_FILE;
   core_sel_pre(OPTM_G_MOUNT_CRT, 0);
   int ss = crt_answer(crtrom_load_quiet(k, card, OPTM_G_MOUNT_CRT, msg));
   shell_crtrom_named(OPTM_G_MOUNT_CRT, ss == SS_OK ? card : NULL);
   return ss;
}

static void put_run_crt(rest_t *r)
{
   char card[UCI_PATH_MAX];
   const char *msg;
   subsys_response(r, runner_crt(uci_card_path(arg(r, "file"), card), &msg));
}

// The upload as it comes, into the cartridge's memory: a byte a word, as roms.c's copy_load
static void crt_sink(rest_t *r, mp_event_t ev, const uint8_t *data, int len)
{
   int k = crt_item();
   uint32_t max = (uint32_t)crtrom_csr_get(CRT_DEVICE, CRT_MAX_HI) << 16;
   if (k < 0)
      return;
   switch (ev) {
   case MP_DATA_START:
   case MP_SUBHEADER:
      core_sel_pre(OPTM_G_MOUNT_CRT, 0);
      crtrom_begin(k);
      r->up_at = 0;
      break;
   case MP_DATA:
      M2M_RAMROM_DEV = CRT_DEVICE;
      for (int i = 0; i < len && r->up_at < max; i++)
         M2M_DEV16[r->up_at++] = data[i];
      break;
   default:
      break;
   }
}

static void post_run_crt(rest_t *r)
{
   const char *msg;
   int k = crt_item();
   if (k < 0) {
      subsys_response(r, SS_SUBSYS_NOT_PRESENT);
      return;
   }
   if (!r->up_parts) {
      subsys_response(r, SS_CANNOT_OPEN_FILE);
      return;
   }
   int type, ss;
   if (core_prep_load(r->up_size, CTX_LOAD_ROM, OPTM_G_MOUNT_CRT, &type, &msg))
      ss = SS_ROM_IMAGE_TOO_LARGE;
   else
      ss = crt_answer(crtrom_parse(k, r->up_size, &msg));
   shell_crtrom_named(OPTM_G_MOUNT_CRT, ss == SS_OK ? (*r->up_name ? r->up_name : "upload.crt") : NULL);
   subsys_response(r, ss);
}

// --- no counterpart -----------------------------------------------------------------------

static void drop(rest_t *r, mp_event_t ev, const uint8_t *data, int len)
{
   (void)r, (void)ev, (void)data, (void)len;
}

static void sidplay(rest_t *r)
{
   subsys_response(r, SS_NOT_IMPLEMENTED);
}

// The U2's answer without a sampler
static void modplay(rest_t *r)
{
   error(r, "Sampler module not available");
   json_response(r, HTTP_NOT_IMPLEMENTED);
}

static const param_t file_params[]  = { { "file", P_REQUIRED } };
static const param_t sid_params[]   = { { "file", P_REQUIRED }, { "songnr", 0 } };
static const param_t songnr_params[] = { { "songnr", 0 } };

const call_t rest_runners_calls[] = {
   CALL(HTTP_PUT, "runners", "sidplay", sidplay, sid_params, 0),
   CALLS(HTTP_POST, "runners", "sidplay", sidplay, songnr_params, drop),
   CALL(HTTP_PUT, "runners", "load_prg", put_load_prg, file_params, 0),
   CALL(HTTP_PUT, "runners", "run_prg", put_run_prg, file_params, 0),
   CALLU(HTTP_POST, "runners", "load_prg", post_load_prg, UPLOAD_MAX),
   CALLU(HTTP_POST, "runners", "run_prg", post_run_prg, UPLOAD_MAX),
   CALL(HTTP_PUT, "runners", "run_crt", put_run_crt, file_params, 0),
   CALLS0(HTTP_POST, "runners", "run_crt", post_run_crt, crt_sink),
   CALL(HTTP_PUT, "runners", "modplay", modplay, file_params, 0),
   CALLS0(HTTP_POST, "runners", "modplay", modplay, drop),
};
const int rest_runners_count = sizeof rest_runners_calls / sizeof rest_runners_calls[0];
