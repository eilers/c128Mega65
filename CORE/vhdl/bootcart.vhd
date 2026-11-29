----------------------------------------------------------------------------------
-- Commodore 128 for MEGA65
--
-- The boot cartridge: a 1 KB ROM the firmware fills, which the C128 finds in place of the
-- slot or the .crt for one run, as the Ultimate's boot cartridge (net/rest_runners.c starts
-- programs with it). Mirrored over ROML: a C64 8K cartridge (EXROM low, so the C128 comes up
-- in C64 mode) or, in C128 mode, an external function ROM.
--
-- Device words (C_DEV_BOOTCART), a byte each in the low half:
--   0x000-0x3FF  the image
--   0x400  W: bit 0 arm: the next C128 reset brings it, bit 1 with it C128 mode;
--             bit 2 disarm: off now, and not at the next reset
--          R: bit 0 armed, bit 1 on, bit 2 the run since the last reset began with it
-- C128 side: a write of $40-$7F to $DFFF turns it off, as the Ultimate's cartridge logic
-- does; the slot and the .crt stay off until the next reset (run_o), as the Ultimate leaves
-- a cartridge off. A long reset press (hard_i) drops it.
--
-- done by Jeff Flitton in 2026 and licensed under GPL v3
----------------------------------------------------------------------------------

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity bootcart is
   port (
      -- C128 side (main clock)
      main_clk_i   : in  std_logic;
      main_rst_i   : in  std_logic;                      -- the C128's reset
      main_hard_i  : in  std_logic;                      -- a long reset press
      main_kill_i  : in  std_logic;                      -- the CPU writes $40-$7F to $DFFF
      main_addr_i  : in  unsigned(9 downto 0);
      main_data_o  : out std_logic_vector(7 downto 0);
      main_on_o    : out std_logic;                      -- the C128 sees it
      main_c128_o  : out std_logic;                      -- as a C128 function ROM
      main_run_o   : out std_logic;                      -- this run began with it

      -- Device bus (QNICE clock)
      qnice_clk_i  : in  std_logic;
      qnice_addr_i : in  std_logic_vector(10 downto 0);
      qnice_data_i : in  std_logic_vector(15 downto 0);
      qnice_ce_i   : in  std_logic;
      qnice_we_i   : in  std_logic;
      qnice_data_o : out std_logic_vector(15 downto 0)
   );
end entity bootcart;

architecture synthesis of bootcart is

   type t_rom is array (0 to 1023) of std_logic_vector(7 downto 0);
   signal rom         : t_rom := (others => x"FF");
   attribute ram_style : string;
   attribute ram_style of rom : signal is "distributed";

   -- CPU side
   signal q_arm       : std_logic := '0';               -- toggles: arm
   signal q_disarm    : std_logic := '0';               -- toggles: disarm
   signal q_c128      : std_logic := '0';
   signal q_ctl_we    : std_logic;
   signal q_ctl_d     : std_logic := '0';
   signal q_stat_m    : std_logic_vector(2 downto 0) := "000";
   signal q_stat_s    : std_logic_vector(2 downto 0) := "000";

   -- C128 side
   signal m_arm_m     : std_logic := '0';
   signal m_arm_s     : std_logic := '0';
   signal m_arm_d     : std_logic := '0';
   signal m_disarm_m  : std_logic := '0';
   signal m_disarm_s  : std_logic := '0';
   signal m_disarm_d  : std_logic := '0';
   signal m_c128_m    : std_logic := '0';
   signal m_c128_s    : std_logic := '0';
   signal m_pending   : std_logic := '0';
   signal m_c128      : std_logic := '0';
   signal m_on        : std_logic := '0';
   signal m_run       : std_logic := '0';
   signal m_rst_d     : std_logic := '0';

   attribute ASYNC_REG : string;
   attribute ASYNC_REG of m_arm_m, m_arm_s, m_disarm_m, m_disarm_s, m_c128_m, m_c128_s,
                          q_stat_m, q_stat_s : signal is "TRUE";

begin

   ---------------------------------------------------------------------------------------------
   -- C128 side (main clock)
   ---------------------------------------------------------------------------------------------

   -- Read as the CPU addresses it, as the system ROMs are
   main_data_o <= rom(to_integer(main_addr_i));
   main_on_o   <= m_on;
   main_c128_o <= m_c128;
   main_run_o  <= m_run;

   p_main : process (main_clk_i)
   begin
      if rising_edge(main_clk_i) then
         m_arm_m    <= q_arm;
         m_arm_s    <= m_arm_m;
         m_arm_d    <= m_arm_s;
         m_disarm_m <= q_disarm;
         m_disarm_s <= m_disarm_m;
         m_disarm_d <= m_disarm_s;
         m_c128_m   <= q_c128;
         m_c128_s   <= m_c128_m;
         m_rst_d    <= main_rst_i;

         if m_arm_s /= m_arm_d then
            m_pending <= '1';
         end if;

         -- A reset brings it if armed, in the mode written with the arm; its end uses the
         -- arm up
         if main_rst_i = '1' then
            m_on   <= m_pending;
            m_run  <= m_pending;
            m_c128 <= m_c128_s;
         elsif m_rst_d = '1' then
            m_pending <= '0';
         end if;

         if main_kill_i = '1' then
            m_on <= '0';
         end if;

         if m_disarm_s /= m_disarm_d or main_hard_i = '1' then
            m_pending <= '0';
            m_on      <= '0';
            m_run     <= '0';
         end if;
      end if;
   end process p_main;

   ---------------------------------------------------------------------------------------------
   -- CPU side (QNICE clock): devices act on the falling edge
   ---------------------------------------------------------------------------------------------

   q_ctl_we     <= '1' when qnice_ce_i = '1' and qnice_we_i = '1' and qnice_addr_i = "100" & x"00"
                   else '0';
   qnice_data_o <= x"00" & rom(to_integer(unsigned(qnice_addr_i(9 downto 0))))
                      when qnice_addr_i(10) = '0' else
                   x"000" & '0' & q_stat_s;

   p_qnice : process (qnice_clk_i)
   begin
      if falling_edge(qnice_clk_i) then
         q_stat_m <= m_run & m_on & m_pending;
         q_stat_s <= q_stat_m;

         if qnice_ce_i = '1' and qnice_we_i = '1' and qnice_addr_i(10) = '0' then
            rom(to_integer(unsigned(qnice_addr_i(9 downto 0)))) <= qnice_data_i(7 downto 0);
         end if;

         -- ce can be high for more than one edge, and is low between two accesses
         q_ctl_d <= q_ctl_we;
         if q_ctl_we = '1' and q_ctl_d = '0' then
            if qnice_data_i(2) = '1' then
               q_disarm <= not q_disarm;
            elsif qnice_data_i(0) = '1' then
               q_c128 <= qnice_data_i(1);
               q_arm  <= not q_arm;
            end if;
         end if;
      end if;
   end process p_qnice;

end architecture synthesis;
