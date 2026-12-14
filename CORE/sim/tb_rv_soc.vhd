----------------------------------------------------------------------------------
-- Commodore 128 for MEGA65
--
-- Testbench for the RISC-V system CPU (M2M/vhdl/rv/rv_soc.vhd). It boots
-- M2M/firmware/test/selftest.rom, which checks the registers, the device bus (the
-- On-Screen-Menu RAM and a RAM with wait states, both modelled here with QNICE's
-- falling-edge timing), the SD card registers, HyperRAM and SDRAM, including code run
-- from each and from the data RAM. The firmware writes PASS or FAIL into row 1 of the On-Screen-Menu.
--
-- With G_HR_IMAGE it runs the real firmware instead (M2M/firmware/build/fw_hr.txt, put
-- into HyperRAM here as the boot ROM would load it; boot ROM test/fwboot.rom jumps to
-- it). config.vhd is the config device and globals.vhd's ROM list the sysinfo device, so
-- the Shell reads the real menu; with no SD card it then stops on its fatal screen for
-- the mandatory ROMs, with the core still in reset.
--
-- done by Jeff Flitton in 2026 and licensed under GPL v3
----------------------------------------------------------------------------------

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use std.textio.all;

use work.sdhost_pkg.all;
use work.globals.all;

entity tb_rv_soc is
   generic (
      G_BOOT_ROM : string  := "selftest.rom";
      G_HR_IMAGE : string  := "";         -- the firmware's image: one 32-bit word per line, in binary
      -- With the firmware: this HyperRAM word reads 0000, an illegal instruction, from the
      -- first cache line fetched with it on (damage), or in that fetch only (a read error).
      -- The firmware must trap and say which it was (fw/trapinfo.c).
      G_HR_BAD      : integer := -1;
      G_HR_BAD_ONCE : boolean := false;
      G_TRACE_HR : boolean := false       -- report every HyperRAM access
   );
end entity tb_rv_soc;

architecture sim of tb_rv_soc is

   constant C_PERIOD     : time    := 20 ns;       -- 50 MHz; the CPU and HyperRAM run at twice that
   constant C_HR_WORDS   : natural := 2 ** 18;     -- addresses wrap: CPU 0x40600000 is word 0
   constant C_HR_LATENCY : natural := 16;          -- 100 MHz clocks before read data
   constant C_DEV_WAIT   : natural := 3;           -- wait clocks of the test device
   constant C_TIMEOUT    : time    := 50 ms;     -- the firmware: sdhost gives up on no card after 14 ms
   constant C_TRAP_TIMEOUT : time  := 500 ms;      -- a trap: the firmware reads its whole image back
   constant C_FIRMWARE   : boolean := G_HR_IMAGE'length > 0;
   constant C_FW_FATAL   : natural := 1 * 45 + 1;  -- where the Shell's fatal screen has what (fw/shell.c)
   constant C_FW_MSG     : natural := 3 * 45 + 1;
   constant C_TRAP       : natural := 32 * 45;     -- lib/trap.c
   constant C_TRAP_INFO  : natural := 27 * 45;     -- fw/trapinfo.c: its five rows above

   signal clk50   : std_logic := '0';
   signal clk100  : std_logic := '1';      -- so that each rising edge of clk50 is one of clk100
   signal reset_n : std_logic := '0';
   signal done    : boolean := false;

   signal ramrom_dev     : std_logic_vector(15 downto 0);
   signal ramrom_addr    : std_logic_vector(27 downto 0);
   signal ramrom_wdata   : std_logic_vector(15 downto 0);
   signal ramrom_rdata   : std_logic_vector(15 downto 0);
   signal ramrom_ce      : std_logic;
   signal ramrom_we      : std_logic;
   signal ramrom_wait    : std_logic;
   signal control_d      : std_logic_vector(255 downto 0);
   signal control_m      : std_logic_vector(255 downto 0);
   signal csr_osm        : std_logic;
   signal csr_reset      : std_logic;
   signal csr_stopped    : std_logic;
   signal osm_xy         : std_logic_vector(15 downto 0);
   signal osm_dxdy       : std_logic_vector(15 downto 0);

   signal hr_write, hr_read : std_logic;
   signal hr_address        : std_logic_vector(31 downto 0);
   signal hr_writedata      : std_logic_vector(15 downto 0);
   signal hr_byteenable     : std_logic_vector(1 downto 0);
   signal hr_burstcount     : std_logic_vector(7 downto 0);
   signal hr_readdata       : std_logic_vector(15 downto 0) := (others => '0');
   signal hr_readdatavalid  : std_logic := '0';
   signal hr_waitrequest    : std_logic := '1';

   signal sr_write, sr_read : std_logic;
   signal sr_address        : std_logic_vector(31 downto 0);
   signal sr_writedata      : std_logic_vector(15 downto 0);
   signal sr_byteenable     : std_logic_vector(1 downto 0);
   signal sr_burstcount     : std_logic_vector(7 downto 0);
   signal sr_readdata       : std_logic_vector(15 downto 0) := (others => '0');
   signal sr_readdatavalid  : std_logic := '0';
   signal sr_waitrequest    : std_logic := '1';
   signal sr_top_seen       : boolean := false;   -- a write reached the last word of 64 MB

   -- On-Screen-Menu RAM and the test device
   type t_words is array (natural range <>) of std_logic_vector(15 downto 0);
   signal vram_data : t_words(0 to 2047) := (others => x"0020");
   signal vram_attr : t_words(0 to 2047) := (others => x"0000");
   signal vram_q    : std_logic_vector(15 downto 0);
   signal dev_ram   : t_words(0 to 255) := (others => x"0000");
   signal dev_q     : std_logic_vector(15 downto 0);
   signal dev_count : natural range 0 to C_DEV_WAIT := 0;
   signal dev_done  : std_logic := '0';
   signal cfg_q     : std_logic_vector(15 downto 0);
   signal sys_q     : std_logic_vector(15 downto 0);

   function str_at(mem : t_words; pos : natural; s : string) return boolean is
   begin
      for i in s'range loop
         if mem(pos + i - s'low)(7 downto 0) /= std_logic_vector(to_unsigned(character'pos(s(i)), 8)) then
            return false;
         end if;
      end loop;
      return true;
   end function str_at;

   function row_text(mem : t_words; pos : natural) return string is
      variable s : string(1 to 45);
   begin
      for i in s'range loop
         s(i) := character'val(to_integer(unsigned(mem(pos + i - 1)(6 downto 0))));
      end loop;
      return s;
   end function row_text;

begin

   clk50   <= not clk50 after C_PERIOD / 2 when not done;
   clk100  <= not clk100 after C_PERIOD / 4 when not done;
   reset_n <= '1' after 200 ns;

   i_dut : entity work.rv_soc
      generic map (
         G_BOOT_ROM => G_BOOT_ROM,
         G_VGA_DX   => 720,
         G_VGA_DY   => 540,
         G_FONT_DX  => 16,
         G_FONT_DY  => 16,
         G_SDRAM    => true
      )
      port map (
         clk50_i            => clk50,
         clk100_i           => clk100,
         reset_n_i          => reset_n,
         uart_rxd_i         => '1',
         uart_txd_o         => open,
         sd_clk_o           => open,
         sd_cmd_o           => open,
         sd_cmd_oe_o        => open,
         sd_cmd_i           => '1',
         sd_dat_o           => open,
         sd_dat_oe_o        => open,
         sd_dat_i           => "1111",
         sd_cd_i            => '1',
         sd2_clk_o          => open,
         sd2_cmd_o          => open,
         sd2_cmd_oe_o       => open,
         sd2_cmd_i          => '1',
         sd2_dat_o          => open,
         sd2_dat_oe_o       => open,
         sd2_dat_i          => "1111",
         sd2_cd_i           => '1',
         sd_eng_i           => (others => '0'),
         sd_eng_o           => open,
         csr_reset_o        => csr_reset,
         csr_pause_o        => open,
         csr_osm_o          => csr_osm,
         csr_keyboard_o     => open,
         csr_joy1_o         => open,
         csr_joy2_o         => open,
         csr_stopped_o      => csr_stopped,
         osm_xy_o           => osm_xy,
         osm_dxdy_o         => osm_dxdy,
         ascal_mode_i       => "00000",
         ascal_mode_o       => open,
         keys_n_i           => not x"0100",    -- F1 held
         control_d_o        => control_d,
         control_m_o        => control_m,
         special_i          => x"0000",
         general_i          => x"0000",
         ramrom_dev_o       => ramrom_dev,
         ramrom_addr_o      => ramrom_addr,
         ramrom_data_o      => ramrom_wdata,
         ramrom_data_i      => ramrom_rdata,
         ramrom_ce_o        => ramrom_ce,
         ramrom_wait_i      => ramrom_wait,
         ramrom_we_o        => ramrom_we,
         hr_write_o         => hr_write,
         hr_read_o          => hr_read,
         hr_address_o       => hr_address,
         hr_writedata_o     => hr_writedata,
         hr_byteenable_o    => hr_byteenable,
         hr_burstcount_o    => hr_burstcount,
         hr_readdata_i      => hr_readdata,
         hr_readdatavalid_i => hr_readdatavalid,
         hr_waitrequest_i   => hr_waitrequest,
         sr_write_o         => sr_write,
         sr_read_o          => sr_read,
         sr_address_o       => sr_address,
         sr_writedata_o     => sr_writedata,
         sr_byteenable_o    => sr_byteenable,
         sr_burstcount_o    => sr_burstcount,
         sr_readdata_i      => sr_readdata,
         sr_readdatavalid_i => sr_readdatavalid,
         sr_waitrequest_i   => sr_waitrequest
      ); -- i_dut

   -----------------------------------------------------------------------------
   -- Device bus: devices act on the falling edge, as in the framework
   -----------------------------------------------------------------------------

   ramrom_rdata <= x"00" & vram_q(7 downto 0) when ramrom_dev = x"0000" or ramrom_dev = x"0001" else
                   cfg_q                      when ramrom_dev = x"0002" else
                   sys_q                      when ramrom_dev = x"00FF" else
                   dev_q                      when ramrom_dev = x"0100" else
                   x"5D4D"                    when ramrom_dev = C_DEV_MOUNT_D8 or ramrom_dev = C_DEV_MOUNT_D9 else
                   x"EEEE";

   i_config : entity work.config
      generic map (G_R3_MEMORY => false)
      port map (clk_i => clk50, address_i => ramrom_addr, data_o => cfg_q);

   -- Sysinfo: the drives, cartridges and ROMs of globals.vhd, as qnice_wrapper.vhd answers.
   -- The drives' devices say they map their images (vd_sd.vhd), whatever is read.
   p_sysinfo : process (clk50)
      variable i : natural;
   begin
      if falling_edge(clk50) then
         i     := to_integer(unsigned(ramrom_addr(7 downto 0)));
         sys_q <= x"0000";
         if ramrom_addr(27 downto 12) = x"0000" then
            if ramrom_addr(11 downto 0) = x"000" then
               sys_q <= std_logic_vector(to_unsigned(C_VDNUM, 16));
            elsif ramrom_addr(11 downto 0) = x"001" then
               sys_q <= C_VD_DEVICE;
            elsif ramrom_addr(11 downto 4) = x"10" and i mod 16 <= C_VD_BUFFER'high then
               sys_q <= C_VD_BUFFER(i mod 16);
            end if;
         elsif ramrom_addr(27 downto 12) = x"0020" then
            case ramrom_addr(11 downto 8) is
               when x"0" =>
                  if ramrom_addr(7 downto 0) = x"00" then
                     sys_q <= std_logic_vector(to_unsigned(C_CRTROMS_MAN_NUM, 16));
                  elsif ramrom_addr(7 downto 0) = x"01" then
                     sys_q <= std_logic_vector(to_unsigned(C_CRTROMS_AUTO_NUM, 16));
                  end if;
               when x"1" =>
                  if i <= C_CRTROMS_MAN'high then
                     sys_q <= C_CRTROMS_MAN(i);
                  end if;
               when x"2" =>
                  if i <= C_CRTROMS_AUTO'high then
                     sys_q <= C_CRTROMS_AUTO(i);
                  end if;
               when x"3" =>
                  if i < C_CRTROMS_AUTO_NAMES'length then
                     sys_q <= std_logic_vector(to_unsigned(character'pos(C_CRTROMS_AUTO_NAMES(i + 1)), 16));
                  end if;
               when others => null;
            end case;
         end if;
      end if;
   end process p_sysinfo;
   ramrom_wait  <= '1' when ramrom_dev = x"0100" and ramrom_ce = '1' and dev_done = '0' else '0';

   p_vram : process (clk50)
      variable a : natural;
   begin
      if falling_edge(clk50) then
         a := to_integer(unsigned(ramrom_addr(10 downto 0)));
         if ramrom_ce = '1' and ramrom_we = '1' then
            if ramrom_dev = x"0000" then
               vram_data(a) <= x"00" & ramrom_wdata(7 downto 0);
            elsif ramrom_dev = x"0001" then
               vram_attr(a) <= x"00" & ramrom_wdata(7 downto 0);
            end if;
         end if;
         if ramrom_dev = x"0001" then
            vram_q <= vram_attr(a);
         else
            vram_q <= vram_data(a);
         end if;
      end if;
   end process p_vram;

   -- Each access waits C_DEV_WAIT clocks, then reads or writes once
   p_dev : process (clk50)
      variable a : natural;
   begin
      if falling_edge(clk50) then
         a := to_integer(unsigned(ramrom_addr(7 downto 0)));
         if ramrom_ce = '0' or ramrom_dev /= x"0100" then
            dev_done  <= '0';
            dev_count <= 0;
         elsif dev_done = '0' then
            if dev_count = C_DEV_WAIT - 1 then
               if ramrom_we = '1' then
                  dev_ram(a) <= ramrom_wdata;
               end if;
               dev_q    <= dev_ram(a);
               dev_done <= '1';
            else
               dev_count <= dev_count + 1;
            end if;
         end if;
      end if;
   end process p_dev;

   -----------------------------------------------------------------------------
   -- HyperRAM: one read burst at a time, waitrequest now and then
   -----------------------------------------------------------------------------

   p_hr : process
      type t_mem is array (0 to C_HR_WORDS - 1) of std_logic_vector(15 downto 0);
      variable mem    : t_mem := (others => x"0000");
      variable lfsr   : std_logic_vector(7 downto 0) := x"5A";
      variable a      : natural := 0;
      variable beats  : natural := 0;
      variable count  : natural;
      variable loaded : boolean := false;
      variable bad    : boolean := false;
      variable v      : std_logic_vector(15 downto 0);
      file     f      : text;
      variable l      : line;
      variable w      : bit_vector(31 downto 0);
   begin
      if C_FIRMWARE and not loaded then
         file_open(f, G_HR_IMAGE, read_mode);
         a := 0;
         while not endfile(f) loop
            readline(f, l);
            read(l, w);
            mem(a)     := to_stdlogicvector(w(15 downto 0));
            mem(a + 1) := to_stdlogicvector(w(31 downto 16));
            a := a + 2;
         end loop;
         file_close(f);
         loaded := true;
      end if;

      wait until rising_edge(clk100);
      hr_readdatavalid <= '0';
      lfsr := lfsr(6 downto 0) & (lfsr(7) xor lfsr(5) xor lfsr(4) xor lfsr(3));

      if hr_waitrequest = '0' and hr_write = '1' then
         if beats = 0 then
            a     := to_integer(unsigned(hr_address)) mod C_HR_WORDS;
            beats := to_integer(unsigned(hr_burstcount));
         end if;
         if hr_byteenable(0) = '1' then
            mem(a)(7 downto 0) := hr_writedata(7 downto 0);
         end if;
         if hr_byteenable(1) = '1' then
            mem(a)(15 downto 8) := hr_writedata(15 downto 8);
         end if;
         if G_TRACE_HR then
            report "HR write " & to_hstring(to_unsigned(a, 20)) & " = " & to_hstring(hr_writedata) &
                   " be " & to_string(hr_byteenable);
         end if;
         a     := (a + 1) mod C_HR_WORDS;
         beats := beats - 1;
      elsif hr_waitrequest = '0' and hr_read = '1' then
         assert beats = 0 report "read inside a write burst" severity failure;
         a     := to_integer(unsigned(hr_address)) mod C_HR_WORDS;
         count := to_integer(unsigned(hr_burstcount));
         assert count >= 1 and count <= 16 report "HyperRAM burst of " & integer'image(count) severity failure;
         if G_TRACE_HR then
            report "HR read " & to_hstring(to_unsigned(a, 20)) & " x " & integer'image(count);
         end if;
         hr_waitrequest <= '1';
         for i in 1 to C_HR_LATENCY loop
            wait until rising_edge(clk100);
         end loop;
         for i in 0 to count - 1 loop
            v := mem((a + i) mod C_HR_WORDS);
            if (a + i) mod C_HR_WORDS = G_HR_BAD then
               if count = 16 and not bad then      -- a cache line's burst
                  bad := true;
                  v   := x"0000";
               elsif bad and not G_HR_BAD_ONCE then
                  v := x"0000";
               end if;
            end if;
            hr_readdata      <= v;
            hr_readdatavalid <= '1';
            wait until rising_edge(clk100);
         end loop;
         hr_readdatavalid <= '0';
      end if;

      hr_waitrequest <= lfsr(0) and lfsr(2);    -- busy a quarter of the time
   end process p_hr;

   -----------------------------------------------------------------------------
   -- SDRAM, as sdram_arbit passes it on: busy now and then (another master's turn). Each
   -- burst must be at most 2 words from an even word, so it never crosses a row, and be
   -- inside the 32 Mi words.
   -----------------------------------------------------------------------------

   p_sr : process
      type t_mem is array (0 to C_HR_WORDS - 1) of std_logic_vector(15 downto 0);
      variable mem   : t_mem := (others => x"0000");
      variable lfsr  : std_logic_vector(7 downto 0) := x"A5";
      variable a     : natural := 0;
      variable beats : natural := 0;
      variable count : natural;
   begin
      wait until rising_edge(clk100);
      sr_readdatavalid <= '0';
      lfsr := lfsr(6 downto 0) & (lfsr(7) xor lfsr(5) xor lfsr(4) xor lfsr(3));

      if sr_waitrequest = '0' and (sr_write = '1' or sr_read = '1') and beats = 0 then
         count := to_integer(unsigned(sr_burstcount));
         assert count = 1 or (count = 2 and sr_address(0) = '0')
            report "SDRAM burst of " & integer'image(count) & " at word " & to_hstring(sr_address) severity failure;
         assert unsigned(sr_address) < 2 ** 25
            report "SDRAM word " & to_hstring(sr_address) & " past 64 MB" severity failure;
      end if;
      if sr_waitrequest = '0' and sr_write = '1' then
         if beats = 0 then
            a     := to_integer(unsigned(sr_address)) mod C_HR_WORDS;
            beats := to_integer(unsigned(sr_burstcount));
            if unsigned(sr_address) = 16#1FFFFFE# then
               sr_top_seen <= true;
            end if;
         end if;
         if sr_byteenable(0) = '1' then
            mem(a)(7 downto 0) := sr_writedata(7 downto 0);
         end if;
         if sr_byteenable(1) = '1' then
            mem(a)(15 downto 8) := sr_writedata(15 downto 8);
         end if;
         a     := (a + 1) mod C_HR_WORDS;
         beats := beats - 1;
      elsif sr_waitrequest = '0' and sr_read = '1' then
         assert beats = 0 report "SDRAM read inside a write burst" severity failure;
         a     := to_integer(unsigned(sr_address)) mod C_HR_WORDS;
         count := to_integer(unsigned(sr_burstcount));
         sr_waitrequest <= '1';
         for i in 1 to 8 loop
            wait until rising_edge(clk100);
         end loop;
         for i in 0 to count - 1 loop
            sr_readdata      <= mem((a + i) mod C_HR_WORDS);
            sr_readdatavalid <= '1';
            wait until rising_edge(clk100);
         end loop;
         sr_readdatavalid <= '0';
      end if;

      sr_waitrequest <= lfsr(1) and lfsr(4);    -- busy a quarter of the time
   end process p_sr;

   -----------------------------------------------------------------------------
   -- Checks
   -----------------------------------------------------------------------------

   p_check : process
   begin
      wait until reset_n = '1';

      if C_FIRMWARE then
         while now < C_TIMEOUT loop
            wait for 10 us;
            exit when str_at(vram_data, C_FW_FATAL, "FATAL ERROR") or str_at(vram_data, C_TRAP, "trap");
         end loop;
         while now < C_TIMEOUT loop             -- the rest of the screen, then the firmware stops
            wait for 10 us;
            exit when csr_stopped = '1';
         end loop;
         wait for 100 us;

         -- The trap asked for: its rows, and the reset button's short press armed
         if G_HR_BAD >= 0 then
            while now < C_TRAP_TIMEOUT loop     -- the image is read back for the last row
               wait for 100 us;
               exit when str_at(vram_data, C_TRAP_INFO + 180, "code ");
            end loop;
            wait for 100 us;
            assert str_at(vram_data, C_TRAP, "trap") and str_at(vram_data, C_TRAP + 6, "00000002") report "trap: not an illegal instruction" severity error;
            assert str_at(vram_data, C_TRAP_INFO, "fw ") and str_at(vram_data, C_TRAP_INFO + 45, "core ") and
                   str_at(vram_data, C_TRAP_INFO + 90, "menu ") and str_at(vram_data, C_TRAP_INFO + 135, "menu ")
               report "trap: rows missing" severity error;
            if G_HR_BAD_ONCE then
               assert str_at(vram_data, C_TRAP_INFO + 180 + 13, ", image ok") and
                      not str_at(vram_data, C_TRAP_INFO + 180 + 9, "0000")
                  report "trap: a read error must leave the image ok" severity error;
            else
               assert str_at(vram_data, C_TRAP_INFO + 180 + 9, "0000, image changed")
                  report "trap: damage not reported" severity error;
            end if;
            assert csr_stopped = '1' report "trap: firmware not marked stopped" severity error;
            for r in 27 to 32 loop
               report "row " & integer'image(r) & ": " & row_text(vram_data, r * 45);
            end loop;
            if str_at(vram_data, C_TRAP, "trap") and str_at(vram_data, C_TRAP + 6, "00000002") and str_at(vram_data, C_TRAP_INFO, "fw ") and
               csr_stopped = '1' and
               ((G_HR_BAD_ONCE and str_at(vram_data, C_TRAP_INFO + 180 + 13, ", image ok")) or
                (not G_HR_BAD_ONCE and str_at(vram_data, C_TRAP_INFO + 180 + 9, "0000, image changed"))) then
               report "ALL CHECKS PASSED";
            end if;
            done <= true;
            wait;
         end if;

         assert not str_at(vram_data, C_TRAP, "trap") report "firmware: trap" severity error;
         assert csr_stopped = '1' report "firmware: fatal screen without the stopped mark" severity error;
         assert str_at(vram_data, C_FW_FATAL, "FATAL ERROR:") report "firmware: no fatal screen" severity error;
         assert str_at(vram_data, C_FW_MSG, "This core needs to load one or more")
            report "firmware: not the mandatory ROMs' message" severity error;
         assert csr_osm = '1' and osm_xy = x"0000" and osm_dxdy = x"2D21"
            report "firmware: screen not shown in full" severity error;
         assert csr_reset = '1' report "core left reset" severity error;
         if not str_at(vram_data, C_TRAP, "trap") and str_at(vram_data, C_FW_FATAL, "FATAL ERROR:") and
            str_at(vram_data, C_FW_MSG, "This core needs to load one or more") and
            csr_osm = '1' and osm_xy = x"0000" and osm_dxdy = x"2D21" and csr_reset = '1' and
            csr_stopped = '1' then
            report "ALL CHECKS PASSED";
         end if;
         done <= true;
         wait;
      end if;

      while now < C_TIMEOUT loop
         wait for 10 us;
         exit when str_at(vram_data, 45, "PASS") or str_at(vram_data, 45, "FAIL");
      end loop;

      assert str_at(vram_data, 45, "PASS")
         report "selftest did not pass: row 1 reads " &
                character'val(to_integer(unsigned(vram_data(45)(7 downto 0)))) &
                character'val(to_integer(unsigned(vram_data(46)(7 downto 0)))) &
                character'val(to_integer(unsigned(vram_data(47)(7 downto 0)))) &
                character'val(to_integer(unsigned(vram_data(48)(7 downto 0)))) & " " &
                character'val(to_integer(unsigned(vram_data(50)(7 downto 0)))) &
                character'val(to_integer(unsigned(vram_data(51)(7 downto 0))))
         severity error;
      assert control_d(127 downto 96) = x"DEADBEEF" report "control_d" severity error;
      assert control_m(255 downto 224) = x"12345678" report "control_m" severity error;
      assert csr_reset = '1' report "core left reset" severity error;
      assert sr_top_seen report "no SDRAM write reached word 1FFFFFE: the address was cut" severity error;

      if str_at(vram_data, 45, "PASS") and control_d(127 downto 96) = x"DEADBEEF" and
         control_m(255 downto 224) = x"12345678" and csr_reset = '1' and sr_top_seen then
         report "ALL CHECKS PASSED";
      end if;
      done <= true;
      wait;
   end process p_check;

end architecture sim;
