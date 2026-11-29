----------------------------------------------------------------------------------
-- Commodore 128 for MEGA65
--
-- Testbench for the boot cartridge (CORE/vhdl/bootcart.vhd). A firmware process drives the
-- device bus as rv_soc.vhd does; the C128 side gets resets, $DFFF writes and ROML reads.
-- Checks:
--   1. the image reads back on the device bus and, mirrored, at the C128's addresses
--   2. idle: off, no run; a reset without an arm changes nothing
--   3. armed (C64 mode): on and run from the reset on, C64 mode; the arm is used up
--   4. a $DFFF kill: off at once, the run (slot and .crt off) stays until the next reset
--   5. the next reset without an arm: no run
--   6. armed in C128 mode: on as a C128 function ROM
--   7. disarm: off, no run, and the next reset doesn't bring it
--   8. a long reset press (hard) drops an arm
--
-- done by Jeff Flitton in 2026 and licensed under GPL v3
----------------------------------------------------------------------------------

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;

entity tb_bootcart is
end entity tb_bootcart;

architecture sim of tb_bootcart is

   constant C_MAIN_PERIOD  : time := 31.7 ns;   -- 31.53 MHz
   constant C_QNICE_PERIOD : time := 20 ns;     -- 50 MHz
   constant W_CTL          : natural := 16#400#;

   signal main_clk  : std_logic := '0';
   signal qnice_clk : std_logic := '0';
   signal m_rst     : std_logic := '0';
   signal m_hard    : std_logic := '0';
   signal m_kill    : std_logic := '0';
   signal m_addr    : unsigned(9 downto 0) := (others => '0');
   signal m_data    : std_logic_vector(7 downto 0);
   signal m_on      : std_logic;
   signal m_c128    : std_logic;
   signal m_run     : std_logic;
   signal q_addr    : std_logic_vector(10 downto 0) := (others => '0');
   signal q_wdata   : std_logic_vector(15 downto 0) := (others => '0');
   signal q_rdata   : std_logic_vector(15 downto 0);
   signal q_ce      : std_logic := '0';
   signal q_we      : std_logic := '0';
   signal done      : boolean := false;

begin

   main_clk  <= not main_clk  after C_MAIN_PERIOD / 2  when not done;
   qnice_clk <= not qnice_clk after C_QNICE_PERIOD / 2 when not done;

   i_dut : entity work.bootcart
      port map (
         main_clk_i   => main_clk,
         main_rst_i   => m_rst,
         main_hard_i  => m_hard,
         main_kill_i  => m_kill,
         main_addr_i  => m_addr,
         main_data_o  => m_data,
         main_on_o    => m_on,
         main_c128_o  => m_c128,
         main_run_o   => m_run,
         qnice_clk_i  => qnice_clk,
         qnice_addr_i => q_addr,
         qnice_data_i => q_wdata,
         qnice_ce_i   => q_ce,
         qnice_we_i   => q_we,
         qnice_data_o => q_rdata
      );

   p_fw : process
      -- rv_soc: ce from a rising edge, devices act on the falling edge, ce low after
      procedure dev(a : natural; w : std_logic; d : natural; r : out natural) is
      begin
         wait until rising_edge(qnice_clk);
         q_ce    <= '1';
         q_we    <= w;
         q_addr  <= std_logic_vector(to_unsigned(a, 11));
         q_wdata <= std_logic_vector(to_unsigned(d, 16));
         wait until rising_edge(qnice_clk);
         r    := to_integer(unsigned(q_rdata));
         q_ce <= '0';
         q_we <= '0';
      end procedure dev;

      procedure wr(a : natural; d : natural) is
         variable dummy : natural;
      begin
         dev(a, '1', d, dummy);
      end procedure wr;

      procedure rd(a : natural; r : out natural) is
      begin
         dev(a, '0', 0, r);
      end procedure rd;

      -- A C128 reset of a few cycles, then time for the status to cross back
      procedure reset(hard : boolean := false) is
      begin
         wait until rising_edge(main_clk);
         m_rst <= '1';
         if hard then
            m_hard <= '1';
         end if;
         for i in 1 to 32 loop
            wait until rising_edge(main_clk);
         end loop;
         m_rst <= '0';
         for i in 1 to 32 loop
            wait until rising_edge(main_clk);
         end loop;
         m_hard <= '0';
         wait for 200 ns;
      end procedure reset;

      procedure settle is
      begin
         wait for 300 ns;
      end procedure settle;

      procedure expect(cond : boolean; what : string) is
      begin
         assert cond report "FAIL: " & what severity error;
      end procedure expect;

      procedure status(armed, is_on, run : std_logic; what : string) is
         variable st : natural;
      begin
         rd(W_CTL, st);
         expect(st = to_integer(unsigned'(run & is_on & armed)), what & ": status " & integer'image(st));
         expect(m_on = is_on and m_run = run, what & ": C128 side");
      end procedure status;

      variable r : natural;
   begin
      wait for 200 ns;

      -- 1. the image
      for i in 0 to 1023 loop
         wr(i, (i * 7 + 3) mod 256);
      end loop;
      for i in 0 to 1023 loop
         rd(i, r);
         expect(r = (i * 7 + 3) mod 256, "readback " & integer'image(i));
      end loop;
      for i in 0 to 1023 loop
         m_addr <= to_unsigned(i, 10);
         wait until rising_edge(main_clk);
         expect(to_integer(unsigned(m_data)) = (i * 7 + 3) mod 256, "C128 read " & integer'image(i));
      end loop;

      -- 2. idle
      status('0', '0', '0', "idle");
      reset;
      status('0', '0', '0', "reset unarmed");

      -- 3. armed, C64 mode
      wr(W_CTL, 1);
      settle;
      status('1', '0', '0', "armed");
      reset;
      status('0', '1', '1', "C64 run");
      expect(m_c128 = '0', "C64 mode");

      -- 4. the kill
      wait until rising_edge(main_clk);
      m_kill <= '1';
      wait until rising_edge(main_clk);
      m_kill <= '0';
      settle;
      status('0', '0', '1', "killed");

      -- 5. the next reset
      reset;
      status('0', '0', '0', "next reset");

      -- 6. C128 mode
      wr(W_CTL, 3);
      settle;
      reset;
      status('0', '1', '1', "C128 run");
      expect(m_c128 = '1', "C128 mode");

      -- 7. disarm while on, and with an arm pending
      wr(W_CTL, 4);
      settle;
      status('0', '0', '0', "disarmed while on");
      wr(W_CTL, 1);
      settle;
      wr(W_CTL, 4);
      settle;
      status('0', '0', '0', "disarmed pending");
      reset;
      status('0', '0', '0', "reset after disarm");

      -- 8. a hard reset
      wr(W_CTL, 1);
      settle;
      reset(hard => true);
      status('0', '0', '0', "hard reset");

      report "ALL CHECKS PASSED";
      done <= true;
      wait;
   end process p_fw;

end architecture sim;
