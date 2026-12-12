----------------------------------------------------------------------------------
-- Commodore 128 for MEGA65
--
-- Testbench for the reset manager (M2M/vhdl/reset_manager.vhd): a short press of the
-- reset button resets the core only, a press of 1.5 s the whole system. While the
-- firmware has stopped (its trap screen, M2M_CSR_STOPPED) a short press resets the
-- whole system too, and that reset holds until the button is up although the system
-- CPU, itself in reset, has dropped the mark by then.
--
-- Run with CORE/scripts/run_reset_manager_nvc.sh.
----------------------------------------------------------------------------------

library ieee;
use ieee.std_logic_1164.all;

entity tb_reset_manager is
end entity tb_reset_manager;

architecture sim of tb_reset_manager is

   constant C_CLK_HZ : natural := 100_000;      -- a slow board clock: 1 ms is 100 clocks
   constant C_PERIOD : time    := 10 us;

   signal clk      : std_logic := '0';
   signal button_n : std_logic := '1';
   signal stop     : std_logic := '0';          -- the firmware stops now
   signal stopped  : std_logic := '0';
   signal m2m_n    : std_logic;
   signal core_n   : std_logic;
   signal m2m_seen : boolean := false;          -- the whole system was reset since the last look
   signal look     : boolean := false;
   signal done     : boolean := false;

begin

   clk <= not clk after C_PERIOD / 2 when not done;

   i_dut : entity work.reset_manager
      generic map (
         BOARD_CLK_SPEED => C_CLK_HZ
      )
      port map (
         CLK            => clk,
         RESET_N        => button_n,
         stopped_i      => stopped,
         reset_m2m_n_o  => m2m_n,
         reset_core_n_o => core_n
      );

   -- The system CPU's register: its reset clears the mark
   p_soc : process (clk)
   begin
      if rising_edge(clk) then
         if m2m_n = '0' then
            stopped <= '0';
         elsif stop = '1' then
            stopped <= '1';
         end if;
      end if;
   end process p_soc;

   p_seen : process (clk)
   begin
      if rising_edge(clk) then
         if look then
            m2m_seen <= false;
         elsif m2m_n = '0' then
            m2m_seen <= true;
         end if;
      end if;
   end process p_seen;

   p_test : process
      variable errors : natural := 0;

      procedure check(ok : boolean; what : string) is
      begin
         if not ok then
            report what severity warning;
            errors := errors + 1;
         end if;
      end procedure check;

      procedure forget is
      begin
         look <= true;
         wait for 1 ms;
         look <= false;
         wait for 1 ms;
      end procedure forget;
   begin
      wait for 100 ms;
      check(m2m_n = '1' and core_n = '1', "in reset with the button up");

      -- A short press: the core only, until 50 ms after the button is up
      forget;
      button_n <= '0';
      wait for 30 ms;                           -- 20 ms of debouncing
      check(core_n = '0' and m2m_n = '1', "short press: core not in reset, or the system");
      wait for 170 ms;
      button_n <= '1';
      wait for 40 ms;
      check(core_n = '0', "short press: core reset ended with the button");
      wait for 60 ms;
      check(core_n = '1' and m2m_n = '1' and not m2m_seen, "short press: system reset, or core still in reset");

      -- A long press: the whole system at 1.5 s
      forget;
      button_n <= '0';
      wait for 1400 ms;
      check(core_n = '0' and m2m_n = '1', "long press: system reset before 1.5 s");
      wait for 200 ms;
      check(core_n = '0' and m2m_n = '0', "long press: no system reset at 1.5 s");
      button_n <= '1';
      wait for 100 ms;
      check(core_n = '1' and m2m_n = '1', "long press: resets held after the button");

      -- The firmware has stopped: a short press resets the whole system, and it stays
      -- in reset while the button is down
      stop <= '1';
      wait for 1 ms;
      stop <= '0';
      wait for 100 ms;
      check(stopped = '1' and core_n = '1' and m2m_n = '1', "stopped: a reset without the button");
      button_n <= '0';
      wait for 30 ms;
      check(core_n = '0' and m2m_n = '0', "stopped: short press did not reset the system");
      wait for 170 ms;
      check(stopped = '0' and m2m_n = '0', "stopped: system reset ended with the mark");
      button_n <= '1';
      wait for 40 ms;
      check(m2m_n = '0', "stopped: system reset ended with the button");
      wait for 60 ms;
      check(core_n = '1' and m2m_n = '1', "stopped: resets held after the button");

      -- The firmware runs again: a short press is the core's alone again
      forget;
      button_n <= '0';
      wait for 200 ms;
      button_n <= '1';
      wait for 100 ms;
      check(core_n = '1' and m2m_n = '1' and not m2m_seen, "after the restart: short press reset the system");

      if errors = 0 then
         report "ALL CHECKS PASSED";
      else
         report integer'image(errors) & " checks failed" severity error;
      end if;
      done <= true;
      wait;
   end process p_test;

end architecture sim;
