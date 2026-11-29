----------------------------------------------------------------------------------
-- MiSTer2MEGA65 Framework
--
-- C128 for MEGA65
-- Global constants (most of them are copied from c64Mega65)
--
-- MiSTer2MEGA65 done by sy2002 and MJoergen in 2022 and licensed under GPL v3
----------------------------------------------------------------------------------

library IEEE;
use IEEE.STD_LOGIC_1164.ALL;
use IEEE.NUMERIC_STD.ALL;

library work;
use work.qnice_tools.all;
use work.video_modes_pkg.all;

package globals is

----------------------------------------------------------------------------------------------------------
-- Firmware
----------------------------------------------------------------------------------------------------------

-- Boot ROM of the system CPU (M2M/firmware), which loads /c128/firmware.bin from the SD card
constant RV_BOOT_ROM              : string  := "../../../M2M/firmware/boot.rom";

----------------------------------------------------------------------------------------------------------
-- Clock Speed(s)
--
-- Important: Make sure that you use very exact numbers - down to the actual Hertz - because some cores
-- rely on these exact numbers. By default M2M supports one core clock speed. In case you need more,
-- then add all the clocks speeds here by adding more constants.
----------------------------------------------------------------------------------------------------------

-- C128 core clock speeds (same as C64)
-- Make sure that you specify very exact values here, because these values will be used in counters
-- in main.vhd and in fpga64_sid_iec.vhd to avoid clock drift at derived clocks
constant CORE_CLK_SPEED_PAL  : natural := 31_527_778; -- Will lead to a C64 clock of 985,243 Hz
constant CORE_CLK_SPEED_NTSC : natural := 32_727_264; -- @TODO: This is MiSTer's value; we will need to adjust it to ours

constant CORE_CLK_SPEED : natural := CORE_CLK_SPEED_PAL;

-- System clock speed (crystal that is driving the FPGA) and QNICE clock speed
-- !!! Do not touch !!!
constant BOARD_CLK_SPEED      : natural := 100_000_000;
constant QNICE_CLK_SPEED      : natural := 50_000_000;   -- a change here has dependencies in rv/rv_soc.vhd

----------------------------------------------------------------------------------------------------------
-- On-Screen-Menu control bit indices (must match OPTM_ITEMS line order in config.vhd)
-- R3-memory builds leave C_MENU_R3_DROP items out of the menu from C_MENU_REU_2M on (2 MB, 16 MB);
-- mega65.vhd moves their later bits back
----------------------------------------------------------------------------------------------------------

constant C_MENU_DRVA_ON          : natural := 6;   -- Drive A on the bus: Drive enabled (default on)
constant C_MENU_DRVA_ID8         : natural := 9;   -- Drive A's bus ID: 8, 9, 10, 11 from here (default 8)
constant C_MENU_DRVA_1541        : natural := 15;  -- Drive A's model: 1541, 1571 (default), 1581, Internal 1581 from here
constant C_MENU_DRVB_ON          : natural := 30;  -- Drive B's (default off)
constant C_MENU_DRVB_ID8         : natural := 33;  -- Drive B's (default 9)
constant C_MENU_DRVB_1541        : natural := 39;  -- Drive B's
constant C_MENU_VIDEO_FOLLOW     : natural := 75;  -- Video Output: Follow 40/80 on both ports
constant C_MENU_VIDEO_40         : natural := 76;  -- Video Output: 40 columns on both ports
constant C_MENU_VIDEO_80         : natural := 77;  -- Video Output: 80 columns on both ports
constant C_MENU_VIDEO_H40_V80    : natural := 81;  -- Dual screen: HDMI 40, VGA 80
constant C_MENU_VIDEO_H80_V40    : natural := 82;  -- Dual screen: HDMI 80, VGA 40
constant C_MENU_VIDEO_SWAP       : natural := 83;  -- Dual screen: HDMI follows 40/80, VGA shows the other
constant C_MENU_JAILBARS_OFF     : natural := 87;
constant C_MENU_JAILBARS_LOW     : natural := 88;
constant C_MENU_JAILBARS_MEDIUM  : natural := 89;
constant C_MENU_JAILBARS_HIGH    : natural := 90;
constant C_MENU_HDMI_720p_50     : natural := 97 ;
constant C_MENU_HDMI_720p_60     : natural := 98 ;
constant C_MENU_HDMI_576p_50     : natural := 99 ;
constant C_MENU_HDMI_576p_50_5_4 : natural := 100;
constant C_MENU_HDMI_640_60      : natural := 101;
constant C_MENU_HDMI_720_5994    : natural := 102;
constant C_MENU_HDMI_800_60      : natural := 103;
constant C_MENU_HDMI_SYNC_OFF    : natural := 116;  -- HDMI Frame Sync: Off (default)
constant C_MENU_HDMI_FF          : natural := 117;  -- HDMI Frame Sync: Flicker-free
constant C_MENU_HDMI_RAW         : natural := 118;  -- HDMI Frame Sync: Raw 50.1 Hz
constant C_MENU_HDMI_AUDIO       : natural := 120;  -- HDMI audio (default on); off selects DVI
constant C_MENU_FLT_NONE         : natural := 106;  -- HDMI filter: No Filter: nearest neighbour
constant C_MENU_FLT_SHARP        : natural := 107;  -- HDMI filter: Sharp Bilinear (default)
constant C_MENU_FLT_BICUBIC      : natural := 108;  -- HDMI filter: Bicubic
constant C_MENU_FLT_SMOOTH       : natural := 109;  -- HDMI filter: Smooth (polyphase)
constant C_MENU_FLT_LANCZOS      : natural := 110;  -- HDMI filter: Lanczos (polyphase)
constant C_MENU_FLT_SCANLINES    : natural := 111;  -- HDMI filter: Scanlines (polyphase), the old CRT emulation
constant C_MENU_FLT_SVIDEO       : natural := 112;  -- HDMI filter: CRT (S-Video) (polyphase, scanlines)
constant C_MENU_FLT_COMPOSITE    : natural := 113;  -- HDMI filter: CRT (Composite) (polyphase, scanlines)
constant C_MENU_VGA_STD          : natural := 126; -- VGA: Standard, scandoubled ~31 kHz (default)
constant C_MENU_VGA_15KHZHSVS    : natural := 130; -- VGA: native 15 kHz, separate HS/VS
constant C_MENU_VGA_15KHZCS      : natural := 131; -- VGA: native 15 kHz, composite sync on pin 13
constant C_MENU_IEC              : natural := 137; -- IEC: Use hardware port
constant C_MENU_JOY_SWAP         : natural := 138; -- Swap joystick ports (default off)
constant C_MENU_AMIGA_P1         : natural := 144; -- Amiga mouse: in port 1 (default Off: both ports as they are)
constant C_MENU_AMIGA_P2         : natural := 145; -- Amiga mouse: in port 2
constant C_MENU_MOUSE_RC         : natural := 147; -- Amiga mouse: MEGA + left button = right button (default off)
constant C_MENU_ATARI_P1         : natural := 151; -- Atari CX30 paddles: in port 1 (default Off: Commodore paddles)
constant C_MENU_ATARI_P2         : natural := 152; -- Atari CX30 paddles: in port 2
constant C_MENU_ATARI_BOTH       : natural := 153; -- Atari CX30 paddles: in both ports
constant C_MENU_REU_OFF          : natural := 159; -- REU: off (default)
constant C_MENU_REU_512K         : natural := 160; -- REU: 512 KB
constant C_MENU_REU_2M           : natural := 161; -- REU: 2 MB
constant C_MENU_REU_16M          : natural := 162; -- REU: 16 MB, not on R3-memory builds
constant C_MENU_R3_DROP          : natural := 1;   -- R3-memory builds don't have it
constant C_MENU_CART_HW          : natural := 171; -- Cartridge: hardware slot (default)
constant C_MENU_CART_CRT         : natural := 172; -- Cartridge: virtual cartridge (.crt)
constant C_MENU_MODEM_DE00       : natural := 182; -- Modem: SwiftLink at $DE00 (Off at 128 is the default)
constant C_MENU_MODEM_DF00       : natural := 183; -- Modem: SwiftLink at $DF00, REU off
constant C_MENU_MODEM_D700       : natural := 184; -- Modem: SwiftLink at $D700
constant C_MENU_UCI              : natural := 187; -- UCI at $DF1C: Ultimate Command Interface (default off)
constant C_MENU_KEYS_4080        : natural := 226; -- Keyboard: real Caps Lock is the 40/80 key (default)
constant C_MENU_KEYS_ASCII       : natural := 227; -- Keyboard: real Caps Lock is ASCII/DIN; F9 latches 40/80
constant C_MENU_HELP_F13         : natural := 230; -- Keyboard: OSM trigger on F13 (Help stays C128 Help)
constant C_MENU_RAM256           : natural := 233; -- 256 KB RAM: banks 2 and 3 (default off)

----------------------------------------------------------------------------------------------------------
-- Video Mode
----------------------------------------------------------------------------------------------------------

-- Rendering constants (in pixels)
--    VGA_*   size of the core's target output post scandoubler
--    FONT_*  size of one OSM character
-- A very detailed explanation/calculation for the rather "uncommon" 768x540 core output post scandoubler
-- can be found here: https://github.com/MJoergen/C64MEGA65/blob/V4/doc/graphics.md
-- If you read from the top to the bottom, then you will learn that after MiSTer crops the output,
-- we receive 384x270 pixels. Multiply by two and we have 768x540.
-- But we need to go for 720x540 so that in the 5:4 and 4:3 modes everything looks correctly.
constant VGA_DX               : natural := 720;
constant VGA_DY               : natural := 540;

-- Analog VGA sync pulse profile for the scandoubled raster.
-- The scandoubler doubles the native ~15.6 kHz line to ~31.3 kHz and leaves
-- the ~50 Hz frame rate unchanged. This profile does not change either period.
-- It only replaces the pulse width and polarity with the standard 640x480
-- values (about 3.8 microseconds, negative sync) so a PC monitor will
-- classify the mode.
-- The width is counted in CORE_CLK_SPEED clocks, which is the 40-column
-- video clock. The 80-column video clock is 32 MHz; that 1.5% difference
-- is about one clock of pulse width and stays inside a monitor's tolerance.
constant VGA_STD_SYNC         : vga_sync_reshaper_cfg_t :=
   make_vga_sync_reshaper_cfg(C_VGA_SYNC_DMT_640X480_60, CORE_CLK_SPEED);

-- Optional digital HDMI output fitting. UNCROPPED is selected while the
-- core's qnice_zoom_crop_o signal is low; CROPPED is selected while it is
-- high. The aspect presets describe the intended physical picture shape, so
-- M2M also handles HDMI modes with non-square encoded pixels correctly.
-- qnice_hdmi_view_size_o optionally selects one of four rational size
-- fractions for the cropped fit; its binary value indexes slots 0 through 3.
-- Every slot defaults to full size. Example:
-- constant HDMI_VIEW : hdmi_view_cfg_t :=
--    make_hdmi_view_cfg(
--       C_HDMI_FIT_LEGACY,
--       C_HDMI_FIT_10_9,
--       (0 => C_HDMI_SCALE_FULL,
--        1 => make_hdmi_scale(4, 5),
--        2 => make_hdmi_scale(9, 14),
--        3 => C_HDMI_SCALE_FULL));
constant HDMI_VIEW            : hdmi_view_cfg_t := C_HDMI_VIEW_LEGACY;

--    FONT_*  size of one OSM character
constant FONT_FILE            : string  := "../font/Anikki-16x16-m2m.rom";
constant FONT_DX              : natural := 16;
constant FONT_DY              : natural := 16;

-- Constants for the OSM screen memory
constant CHARS_DX             : natural := VGA_DX / FONT_DX;
constant CHARS_DY             : natural := VGA_DY / FONT_DY;
constant CHAR_MEM_SIZE        : natural := CHARS_DX * CHARS_DY;
constant VRAM_ADDR_WIDTH      : natural := f_log2(CHAR_MEM_SIZE);


----------------------------------------------------------------------------------------------------------
-- Commodore 128 specific devices
----------------------------------------------------------------------------------------------------------
constant C_DEV_RAM            : std_logic_vector(15 downto 0) := x"0100"; -- RAM
constant C_DEV_SYSTEM_ROM     : std_logic_vector(15 downto 0) := x"0101"; -- boot0.rom
constant C_DEV_DRIVE_ROM      : std_logic_vector(15 downto 0) := x"0102"; -- the drives' DOS ROMs, fed from C_HMAP_DRVROM (drive_rom_server.vhd)
constant C_DEV_VDRIVES        : std_logic_vector(15 downto 0) := x"0103"; -- vdrives.vhd
constant C_DEV_MOUNT_D8       : std_logic_vector(15 downto 0) := x"0104"; -- drive 8: block table of its image on the SD card (vd_sd.vhd)
constant C_DEV_MOUNT_D9       : std_logic_vector(15 downto 0) := x"0105"; -- drive 9: block table of its image on the SD card (vd_sd.vhd)
constant C_DEV_CRT            : std_logic_vector(15 downto 0) := x"0106"; -- virtual cartridge (.crt), loaded into HyperRAM (R3 memory) or SDRAM
constant C_DEV_PHYS1581       : std_logic_vector(15 downto 0) := x"0108"; -- internal floppy diagnostics (physical_1581_diag), same id as C64MEGA65
constant C_DEV_UCI            : std_logic_vector(15 downto 0) := x"0109"; -- Ultimate Command Interface: registers and buffer (uci.vhd)
constant C_DEV_REU_SD         : std_logic_vector(15 downto 0) := x"010A"; -- the REU's SD card DMA and cache drop (reu_sd.vhd)
constant C_DEV_NET            : std_logic_vector(15 downto 0) := x"010B"; -- network: the 6551's FIFOs, the Ethernet MAC, the device DNA (net.vhd)
constant C_DEV_DMA            : std_logic_vector(15 downto 0) := x"010C"; -- the system CPU's bus DMA into C128 memory (c128_dma.vhd)
constant C_DEV_INPUT          : std_logic_vector(15 downto 0) := x"010D"; -- REST machine:input and debugreg: keys, joysticks, POT lines, $D7FF (input_inject.vhd)
constant C_DEV_VDC            : std_logic_vector(15 downto 0) := x"010E"; -- the VDC's RAM and registers, read without side effects (vdc_peek.vhd)
constant C_DEV_CMDHD          : std_logic_vector(15 downto 0) := x"010F"; -- the CMD HD: boot ROM, SCSI buffer, controls (cmdhd/cmdhd.vhd)
constant C_DEV_BOOTCART       : std_logic_vector(15 downto 0) := x"0110"; -- the boot cartridge: ROM image and controls (bootcart.vhd)

-- The system ROM (C_DEV_SYSTEM_ROM): boot0.rom (72 KB, MiSTer's banks 0-17), then the internal
-- function ROM (32 KB)
constant C_FUNC_ROM_AT        : natural := 16#12000#;
constant C_SYS_ROM_SIZE       : natural := C_FUNC_ROM_AT + 16#8000#;   -- 104 KB: 26 block RAM tiles

----------------------------------------------------------------------------------------------------------
-- HyperRAM memory map (in units of 4kW, i.e. one window is 8 kB)
-- Layout and rationale: doc/hyperram-map.md
----------------------------------------------------------------------------------------------------------

constant C_HMAP_M2M           : std_logic_vector(15 downto 0) := x"0000";     -- ascal framebuffer: 1 MiB
constant C_HMAP_DRVROM        : std_logic_vector(15 downto 0) := x"0080";     -- drive ROM library (boot1.rom): 192 KiB, up to 0x097
-- 0x0098-0x00FF: free
constant C_HMAP_REU           : std_logic_vector(15 downto 0) := x"0100";     -- REU on R3: 2 MiB
constant C_HMAP_CRT           : std_logic_vector(15 downto 0) := x"0200";     -- Virtual cartridge on R3: 2 MiB
constant C_HMAP_FIRMWARE      : std_logic_vector(15 downto 0) := x"0300";     -- RISC-V system CPU's firmware: up to 0x3FE
constant C_HMAP_SIZE          : std_logic_vector(15 downto 0) := x"0400";     -- Total HyperRAM size: 8 MB

-- SDRAM (R4 and later), in the same units: 64 MiB, 0x0000-0x1FFF
constant C_SMAP_CRT           : std_logic_vector(15 downto 0) := x"0200";     -- Virtual cartridge: 4 MiB
constant C_SMAP_REU           : std_logic_vector(15 downto 0) := x"0800";     -- REU: up to 16 MiB

----------------------------------------------------------------------------------------------------------
-- Virtual Drive Management System
----------------------------------------------------------------------------------------------------------

-- Virtual drive management system (handled by vdrives.vhd and the firmware)
-- If you are not using virtual drives, make sure that:
--    C_VDNUM        is 0
--    C_VD_DEVICE    is x"EEEE"
--    C_VD_BUFFER    is (x"EEEE", x"EEEE")
-- Otherwise make sure that you wire C_VD_DEVICE in the qnice_ramrom_devices process and that you
-- have as many appropriately sized RAM buffers for disk images as you have drives
type vd_buf_array is array(natural range <>) of std_logic_vector;
constant C_VDNUM              : natural := 2;                                     -- amount of virtual drives; maximum is 15
constant C_VD_DEVICE          : std_logic_vector(15 downto 0) := C_DEV_VDRIVES;   -- device number of vdrives.vhd device
constant C_VD_BUFFER          : vd_buf_array := (C_DEV_MOUNT_D8,
                                                 C_DEV_MOUNT_D9,
                                                 x"EEEE");                        -- Always finish the array using x"EEEE"

----------------------------------------------------------------------------------------------------------
-- System for handling simulated cartridges and ROM loaders
----------------------------------------------------------------------------------------------------------

type crtrom_buf_array is array(natural range<>) of std_logic_vector;
constant ENDSTR : character := character'val(0);

-- Cartridges and ROMs can be stored into QNICE devices, HyperRAM and SDRAM
constant C_CRTROMTYPE_DEVICE     : std_logic_vector(15 downto 0) := x"0000";
constant C_CRTROMTYPE_HYPERRAM   : std_logic_vector(15 downto 0) := x"0001";
constant C_CRTROMTYPE_SDRAM      : std_logic_vector(15 downto 0) := x"0002";           -- @TODO/RESERVED for future R4 boards
constant C_CRTROMTYPE_CORE       : std_logic_vector(15 downto 0) := x"0005";           -- the firmware's core code loads it (core_crtrom_load, core_rom_autoload)

-- Types of automatically loaded ROMs:
-- If a mandatory file is missing, then the core outputs the missing file and goes fatal
constant C_CRTROMTYPE_MANDATORY  : std_logic_vector(15 downto 0) := x"0003";
constant C_CRTROMTYPE_OPTIONAL   : std_logic_vector(15 downto 0) := x"0004";


-- Manually loadable ROMs and cartridges as defined in config.vhd
-- If you are not using this, then make sure that:
--    C_CRTROM_MAN_NUM    is 0
--    C_CRTROMS_MAN       is (x"EEEE", x"EEEE", x"EEEE")
-- Each entry of the array consists of two constants:
--    1) Type of CRT or ROM: Load to a QNICE device, load into HyperRAM, load into SDRAM
--    2) If (1) = QNICE device, then this is the device ID
--       else it is a 4k window in HyperRAM or in SDRAM
-- In case we are loading to a QNICE device, then the control and status register is located at the 4k window 0xFFFF.
-- @TODO: See @TODO for more details about the control and status register
-- In the order of their menu items.
-- The core's own (C_CRTROMTYPE_CORE): the firmware loads them (CORE/firmware/core.c), the second
-- word says which.
constant C_CRTROMS_MAN_NUM       : natural := 18;                                      -- amount of manually loadable ROMs and carts (the firmware's CRTROM_MAX)
constant C_CRTROMS_MAN           : crtrom_buf_array := ( C_CRTROMTYPE_CORE, x"0016",      -- the Drive A submenu: 1541 ROM:%s
                                                         C_CRTROMTYPE_CORE, x"0017",      -- 1571 ROM:%s
                                                         C_CRTROMTYPE_CORE, x"0018",      -- 1581 ROM:%s
                                                         C_CRTROMTYPE_CORE, x"0019",      -- the Drive B submenu: 1541 ROM:%s
                                                         C_CRTROMTYPE_CORE, x"001A",      -- 1571 ROM:%s
                                                         C_CRTROMTYPE_CORE, x"001B",      -- 1581 ROM:%s
                                                         C_CRTROMTYPE_CORE, x"0003",      -- the CMD HD submenu: Image:%s
                                                         C_CRTROMTYPE_CORE, x"001D",      -- Boot ROM:%s
                                                         C_CRTROMTYPE_CORE, x"0000",      -- the REU's File:%s menu item
                                                         C_CRTROMTYPE_DEVICE, C_DEV_CRT,  -- the CRT:%s menu item
                                                         C_CRTROMTYPE_CORE, x"0001",      -- Boot:%s, the .crt loaded at every start
                                                         C_CRTROMTYPE_CORE, x"0010",      -- the System ROMs submenu: C128 KERNAL:%s
                                                         C_CRTROMTYPE_CORE, x"0011",      -- C128 BASIC:%s
                                                         C_CRTROMTYPE_CORE, x"0012",      -- C64 KERNAL:%s
                                                         C_CRTROMTYPE_CORE, x"0013",      -- C64 BASIC:%s
                                                         C_CRTROMTYPE_CORE, x"0014",      -- Characters:%s
                                                         C_CRTROMTYPE_CORE, x"0015",      -- Function ROM:%s
                                                         C_CRTROMTYPE_CORE, x"0002",      -- Load settings, a .cfg file
                                                         x"EEEE");                     -- Always finish the array using x"EEEE"

-- Automatically loaded ROMs: These ROMs are loaded before the core starts
--
-- Works similar to manually loadable ROMs and cartridges and each line item has two additional parameters:
--    1) and 2) see above
--    3) Mandatory or optional ROM
--    4) Start address of ROM file name within C_CRTROM_AUTO_NAMES
-- If you are not using this, then make sure that:
--    C_CRTROMS_AUTO_NUM  is 0
--    C_CRTROMS_AUTO      is (x"EEEE", x"EEEE", x"EEEE", x"EEEE", x"EEEE")
-- How to pass the filenames of the ROMs to the framework:
--    C_CRTROMS_AUTO_NAMES is a concatenation of all filenames (see config.vhd's WHS_DATA for an example of how to concatenate)
--    The start addresses of the filename can be determined similarly to how it is done in config.vhd's HELP_x_START
--    using a concatenated addition and VHDL's string length operator.
--    IMPORTANT: a) The framework is not doing any consistency or error check when it comes to C_CRTROMS_AUTO_NAMES, so you
--                  need to be extra careful that the string itself plus the start position of the namex are correct.
--               b) Don't forget to zero-terminate each of your substrings of C_CRTROMS_AUTO_NAMES by adding "& ENDSTR;"
--               c) Don't forget to finish the C_CRTROMS_AUTO array with x"EEEE"

-- C128 core specific ROMs
constant BOOT_0 : string := "/c128/boot0.rom" & ENDSTR;
constant BOOT_1 : string := "/c128/boot1.rom" & ENDSTR;
constant BOOT_0_START : std_logic_vector(15 downto 0) := x"0000";
constant BOOT_1_START : std_logic_vector(15 downto 0) := std_logic_vector(to_unsigned(BOOT_0'length, 16));

-- M2M framework constants
constant C_CRTROMS_AUTO_NUM      : natural := 2;                                       -- Amount of automatically loadable ROMs and carts, maximum is 16
constant C_CRTROMS_AUTO_NAMES    : string := BOOT_0 & BOOT_1;
constant C_CRTROMS_AUTO          : crtrom_buf_array := (C_CRTROMTYPE_DEVICE, C_DEV_SYSTEM_ROM, C_CRTROMTYPE_MANDATORY, BOOT_0_START, 
                                                        C_CRTROMTYPE_CORE, C_DEV_DRIVE_ROM, C_CRTROMTYPE_MANDATORY, BOOT_1_START,  -- into C_HMAP_DRVROM (drvrom.c)
                                                        x"EEEE");                     -- Always finish the array using x"EEEE"

----------------------------------------------------------------------------------------------------------
-- Audio filters
--
-- If you use audio filters, then you need to copy the correct values from the MiSTer core
-- that you are porting: sys/sys_top.v
----------------------------------------------------------------------------------------------------------

-- Sample values from the C64. Should be equal on the C128.
constant audio_flt_rate : std_logic_vector(31 downto 0) := std_logic_vector(to_signed(7056000, 32));
constant audio_cx       : std_logic_vector(39 downto 0) := std_logic_vector(to_signed(4258969, 40));
constant audio_cx0      : std_logic_vector( 7 downto 0) := std_logic_vector(to_signed(3, 8));
constant audio_cx1      : std_logic_vector( 7 downto 0) := std_logic_vector(to_signed(2, 8));
constant audio_cx2      : std_logic_vector( 7 downto 0) := std_logic_vector(to_signed(1, 8));
constant audio_cy0      : std_logic_vector(23 downto 0) := std_logic_vector(to_signed(-6216759, 24));
constant audio_cy1      : std_logic_vector(23 downto 0) := std_logic_vector(to_signed( 6143386, 24));
constant audio_cy2      : std_logic_vector(23 downto 0) := std_logic_vector(to_signed(-2023767, 24));
constant audio_att      : std_logic_vector( 4 downto 0) := "00000";
constant audio_mix      : std_logic_vector( 1 downto 0) := "00"; -- 0 - no mix, 1 - 25%, 2 - 50%, 3 - 100% (mono)

end package globals;
