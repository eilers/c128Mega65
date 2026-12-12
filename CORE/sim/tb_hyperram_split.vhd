----------------------------------------------------------------------------------
-- Commodore 128 for MEGA65
--
-- tb_hyperram_split: hyperram_ctrl.vhd's G_SPLIT_READS, behind the real avm_arbit_general,
-- hyperram_errata and hyperram_config, with a model of the device below hyperram_ctrl. The
-- model reads each command off the HyperBus (CS#, the three command-address words) and sends
-- a read's words one a clock from 3 clocks after hb_read_o rises, for as long as CS# is low;
-- RWDS asks for double latency at random. Three masters as framework.vhd has them: 0 the CPU
-- (16-word line fills at 16-word boundaries, 2-word reads and writes), 2 the scaler (64-word
-- reads and writes at 64-word boundaries), 1 the core by G_MODE:
--   0 nothing                    1 the old REU cache: 8- and 4-word reads anywhere, 1-word writes
--   2 crt_cacher's fills         3 reu_sd saving from an unaligned REU address
--   4 all of them, and reads of 1 to 255 words anywhere
--
-- Checks: every master gets its own words, in order; with G_SPLIT no read the device sees runs
-- from mid half-page into the next or across a 512-word row. Reports the core's read latency
-- and a checksum of the device's transactions, clock by clock, to compare runs.
--
-- done by Jeff Flitton in 2026 and licensed under GPL v3
----------------------------------------------------------------------------------

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use ieee.math_real.all;

entity tb_hyperram_split is
   generic (
      G_SPLIT : boolean  := true;
      G_MODE  : natural  := 4;
      G_SEED  : positive := 1;
      G_OPS   : natural  := 3000     -- the core's requests; the others run until it is done
   );
end entity tb_hyperram_split;

architecture sim of tb_hyperram_split is

   constant C_CLK   : time    := 10 ns;
   constant C_WORDS : natural := 65536;     -- the model's memory, address mod 64 Ki words

   type t_mem is array (0 to C_WORDS - 1) of std_logic_vector(15 downto 0);

   function init_mem return t_mem is
      variable m : t_mem;
   begin
      for i in m'range loop
         m(i) := std_logic_vector(to_unsigned(((i mod 4096) * 40503 + i / 4096 * 7 + 12345) mod 65536, 16));
      end loop;
      return m;
   end function init_mem;

   signal clk     : std_logic := '0';
   signal rst     : std_logic := '1';
   signal running : boolean   := true;
   signal core_done  : boolean := false;    -- the core finished its requests
   signal timer_done : boolean := false;    -- mode 0: the run's time is up

   -- masters: 2 scaler, 1 core, 0 CPU
   signal s_write, s_read, s_wait, s_rvalid : std_logic_vector(2 downto 0) := (others => '0');
   signal s_addr  : std_logic_vector(3 * 32 - 1 downto 0) := (others => '0');
   signal s_wdata : std_logic_vector(3 * 16 - 1 downto 0) := (others => '0');
   signal s_be    : std_logic_vector(3 * 2 - 1 downto 0)  := (others => '1');
   signal s_burst : std_logic_vector(3 * 8 - 1 downto 0)  := (others => '0');
   signal s_rdata : std_logic_vector(3 * 16 - 1 downto 0);

   -- arbiter -> split -> errata -> ctrl
   signal a_write, a_read, a_wait, a_rvalid : std_logic;
   signal a_addr  : std_logic_vector(31 downto 0);
   signal a_wdata, a_rdata : std_logic_vector(15 downto 0);
   signal a_be    : std_logic_vector(1 downto 0);
   signal a_burst : std_logic_vector(7 downto 0);
   signal p_write, p_read, p_wait, p_rvalid : std_logic;
   signal p_addr  : std_logic_vector(31 downto 0);
   signal p_wdata, p_rdata : std_logic_vector(15 downto 0);
   signal p_be    : std_logic_vector(1 downto 0);
   signal p_burst : std_logic_vector(7 downto 0);
   signal f_write, f_read, f_wait, f_rvalid : std_logic;
   signal f_addr  : std_logic_vector(31 downto 0);
   signal f_wdata, f_rdata : std_logic_vector(15 downto 0);
   signal f_be    : std_logic_vector(1 downto 0);
   signal f_burst : std_logic_vector(7 downto 0);
   signal c_write, c_read, c_wait, c_rvalid : std_logic;
   signal c_addr  : std_logic_vector(31 downto 0);
   signal c_wdata, c_rdata : std_logic_vector(15 downto 0);
   signal c_be    : std_logic_vector(1 downto 0);
   signal c_burst : std_logic_vector(7 downto 0);

   -- the device side of hyperram_ctrl
   signal hb_rstn, hb_csn, hb_dq_oe, hb_rwds_oe, hb_read : std_logic;
   signal hb_ck   : std_logic_vector(1 downto 0);
   signal hb_dout : std_logic_vector(15 downto 0);
   signal hb_rwds_out : std_logic_vector(1 downto 0);
   signal hb_din  : std_logic_vector(15 downto 0) := (others => '0');
   signal hb_ie   : std_logic := '0';
   signal hb_rwds : std_logic := '0';
   signal cnt_long, cnt_short : unsigned(31 downto 0);

   type   t_nat3 is array (0 to 2) of natural;
   signal m_errors  : t_nat3  := (others => 0);
   type   t_bool3 is array (0 to 2) of boolean;
   signal m_done    : t_bool3 := (others => false);
   signal bad_piece : natural := 0;          -- reads that reached the device as the rule forbids
   signal pieces    : natural := 0;
   signal checksum  : natural := 0;
   signal cycles    : natural := 0;

   procedure fail(variable e : inout natural; msg : string) is
   begin
      report msg severity error;
      e := e + 1;
   end procedure fail;

begin

   clk <= not clk after C_CLK / 2 when running;
   core_done <= m_done(1);

   i_arbit : entity work.avm_arbit_general
      generic map (
         G_NUM_SLAVES   => 3,
         G_FREQ_HZ      => 100_000_000,
         G_ADDRESS_SIZE => 32,
         G_DATA_SIZE    => 16
      )
      port map (
         clk_i                 => clk,
         rst_i                 => rst,
         s_avm_write_i         => s_write,
         s_avm_read_i          => s_read,
         s_avm_address_i       => s_addr,
         s_avm_writedata_i     => s_wdata,
         s_avm_byteenable_i    => s_be,
         s_avm_burstcount_i    => s_burst,
         s_avm_readdata_o      => s_rdata,
         s_avm_readdatavalid_o => s_rvalid,
         s_avm_waitrequest_o   => s_wait,
         m_avm_write_o         => a_write,
         m_avm_read_o          => a_read,
         m_avm_address_o       => a_addr,
         m_avm_writedata_o     => a_wdata,
         m_avm_byteenable_o    => a_be,
         m_avm_burstcount_o    => a_burst,
         m_avm_readdata_i      => a_rdata,
         m_avm_readdatavalid_i => a_rvalid,
         m_avm_waitrequest_i   => a_wait
      );

   p_write  <= a_write;
   p_read   <= a_read;
   p_addr   <= a_addr;
   p_wdata  <= a_wdata;
   p_be     <= a_be;
   p_burst  <= a_burst;
   a_rdata  <= p_rdata;
   a_rvalid <= p_rvalid;
   a_wait   <= p_wait;

   i_errata : entity work.hyperram_errata
      port map (
         clk_i                 => clk,
         rst_i                 => rst,
         s_avm_waitrequest_o   => p_wait,
         s_avm_write_i         => p_write,
         s_avm_read_i          => p_read,
         s_avm_address_i       => p_addr,
         s_avm_writedata_i     => p_wdata,
         s_avm_byteenable_i    => p_be,
         s_avm_burstcount_i    => p_burst,
         s_avm_readdata_o      => p_rdata,
         s_avm_readdatavalid_o => p_rvalid,
         m_avm_waitrequest_i   => f_wait,
         m_avm_write_o         => f_write,
         m_avm_read_o          => f_read,
         m_avm_address_o       => f_addr,
         m_avm_writedata_o     => f_wdata,
         m_avm_byteenable_o    => f_be,
         m_avm_burstcount_o    => f_burst,
         m_avm_readdata_i      => f_rdata,
         m_avm_readdatavalid_i => f_rvalid
      );

   i_config : entity work.hyperram_config
      generic map (
         G_LATENCY => 4
      )
      port map (
         clk_i                 => clk,
         rst_i                 => rst,
         s_avm_write_i         => f_write,
         s_avm_read_i          => f_read,
         s_avm_address_i       => f_addr,
         s_avm_writedata_i     => f_wdata,
         s_avm_byteenable_i    => f_be,
         s_avm_burstcount_i    => f_burst,
         s_avm_readdata_o      => f_rdata,
         s_avm_readdatavalid_o => f_rvalid,
         s_avm_waitrequest_o   => f_wait,
         m_avm_write_o         => c_write,
         m_avm_read_o          => c_read,
         m_avm_address_o       => c_addr,
         m_avm_writedata_o     => c_wdata,
         m_avm_byteenable_o    => c_be,
         m_avm_burstcount_o    => c_burst,
         m_avm_readdata_i      => c_rdata,
         m_avm_readdatavalid_i => c_rvalid,
         m_avm_waitrequest_i   => c_wait
      );

   i_ctrl : entity work.hyperram_ctrl
      generic map (
         G_LATENCY     => 4,
         G_SPLIT_READS => G_SPLIT
      )
      port map (
         clk_i               => clk,
         rst_i               => rst,
         avm_waitrequest_o   => c_wait,
         avm_write_i         => c_write,
         avm_read_i          => c_read,
         avm_address_i       => c_addr,
         avm_writedata_i     => c_wdata,
         avm_byteenable_i    => c_be,
         avm_burstcount_i    => c_burst,
         avm_readdata_o      => c_rdata,
         avm_readdatavalid_o => c_rvalid,
         count_long_o        => cnt_long,
         count_short_o       => cnt_short,
         hb_rstn_o           => hb_rstn,
         hb_csn_o            => hb_csn,
         hb_ck_ddr_o         => hb_ck,
         hb_dq_ddr_in_i      => hb_din,
         hb_dq_ddr_out_o     => hb_dout,
         hb_dq_oe_o          => hb_dq_oe,
         hb_dq_ie_i          => hb_ie,
         hb_rwds_ddr_out_o   => hb_rwds_out,
         hb_rwds_oe_o        => hb_rwds_oe,
         hb_rwds_in_i        => hb_rwds,
         hb_read_o           => hb_read
      );

   -- The device. Writes: the words hyperram_ctrl takes at its Avalon port, as it sends them
   -- on. Reads: off the HyperBus, each transaction checked against the rule when CS# rises.
   p_dev : process (clk)
      variable mem       : t_mem := init_mem;
      variable wr_left   : natural := 0;
      variable wr_addr   : natural := 0;
      variable csn_d     : std_logic := '1';
      variable ca        : std_logic_vector(47 downto 0);
      variable ca_k      : natural := 3;
      variable is_rd     : boolean := false;
      variable rd_first  : natural := 0;
      variable rd_addr   : natural := 0;
      variable rd_n      : natural := 0;
      variable rd_wait   : integer := -1;
      variable hb_read_d : std_logic := '0';
      variable s1, s2    : positive := G_SEED + 7;
      variable r         : real;
      variable h         : natural;
      variable sum       : natural := 0;
      variable t         : natural := 0;
   begin
      if rising_edge(clk) then
         t := t + 1;
         uniform(s1, s2, r);
         hb_rwds <= '1' when r < 0.1 else '0';      -- the device is refreshing: double latency

         if c_wait = '0' and c_write = '1' and c_addr(31) = '1' and wr_left = 0 then
            null;                                    -- hyperram_config's register write
         elsif c_wait = '0' and c_write = '1' then
            if wr_left = 0 then
               wr_addr := to_integer(unsigned(c_addr(15 downto 0)));
               wr_left := to_integer(unsigned(c_burst));
            end if;
            for b in 0 to 1 loop
               if c_be(b) = '1' then
                  mem(wr_addr mod C_WORDS)(8 * b + 7 downto 8 * b) := c_wdata(8 * b + 7 downto 8 * b);
               end if;
            end loop;
            wr_addr := wr_addr + 1;
            wr_left := wr_left - 1;
         end if;

         if hb_csn = '0' and csn_d = '1' then        -- CS# fell: a transaction
            ca_k    := 0;
            is_rd   := false;
            rd_n    := 0;
            rd_wait := -1;
            sum     := (sum + t * 5) mod 1_000_000_007;
         end if;
         if hb_csn = '0' and hb_dq_oe = '1' and ca_k < 3 then
            ca(47 - 16 * ca_k downto 32 - 16 * ca_k) := hb_dout;
            ca_k := ca_k + 1;
            if ca_k = 3 then
               is_rd    := ca(47) = '1' and ca(46) = '0';
               rd_first := (to_integer(unsigned(ca(28 downto 16))) * 8 +
                            to_integer(unsigned(ca(2 downto 0)))) mod C_WORDS;
               rd_addr  := rd_first;
               sum      := (sum + rd_first * 3) mod 1_000_000_007;
            end if;
         end if;

         hb_ie <= '0';
         if hb_read = '1' and hb_read_d = '0' then
            rd_wait := 3;
         end if;
         hb_read_d := hb_read;
         if rd_wait > 0 then
            rd_wait := rd_wait - 1;
         elsif rd_wait = 0 and hb_csn = '0' and is_rd then
            hb_din  <= mem(rd_addr mod C_WORDS);
            hb_ie   <= '1';
            rd_addr := rd_addr + 1;
         end if;
         if c_rvalid = '1' then
            rd_n := rd_n + 1;                        -- the words the controller took
         end if;

         if hb_csn = '1' and csn_d = '0' then        -- CS# rose: the transaction is over
            sum := (sum + t * 11 + rd_n) mod 1_000_000_007;
            if is_rd then
               pieces <= pieces + 1;
               h := rd_first mod 8;
               if (h /= 0 and h + rd_n > 8) or (rd_first mod 512) + rd_n > 512 then
                  bad_piece <= bad_piece + 1;
                  if G_SPLIT then
                     report "a read the device may pause in: word " & integer'image(rd_first) &
                            ", " & integer'image(rd_n) & " words" severity error;
                  end if;
               end if;
            end if;
            rd_wait := -1;
         end if;
         csn_d := hb_csn;
         checksum <= sum;
         cycles   <= t;
      end if;
   end process p_dev;

   -- Each master: requests one at a time from its own 16 Ki words, which only it writes, so
   -- it knows what each read must return
   g_master : for m in 0 to 2 generate
      p_master : process
         variable model   : t_mem := init_mem;
         variable s1, s2  : positive := G_SEED * 3 + m + 1;
         variable r       : real;
         variable base    : natural := m * 16384;
         variable a, n, k : natural;
         variable is_rd   : boolean;
         variable t0      : natural;
         variable lat_sum : natural := 0;
         variable lat_max : natural := 0;
         variable n_rd    : natural := 0;
         variable d       : std_logic_vector(15 downto 0);
         variable e       : std_logic_vector(1 downto 0);
         variable ops     : natural := 0;
         variable kind    : natural;
         variable n_err   : natural := 0;

         impure function rnd(lim : natural) return natural is
         begin
            uniform(s1, s2, r);
            return integer(floor(r * real(lim)));
         end function rnd;

      begin
         s_read(m)  <= '0';
         s_write(m) <= '0';
         wait until rst = '0';
         wait until rising_edge(clk);
         loop
            exit when m = 1 and ops = G_OPS;
            exit when m /= 1 and ((G_MODE /= 0 and core_done) or timer_done);
            if m = 1 and G_MODE = 0 then
               exit;
            end if;
            ops := ops + 1;
            -- the request: a (word offset in the master's region), n words, read or write
            case m is
               when 0 =>                                   -- the CPU
                  kind := rnd(10);
                  if kind < 5 then
                     is_rd := true;  n := 16; a := rnd(1024) * 16;
                  elsif kind < 8 then
                     is_rd := true;  n := 2;  a := rnd(8192) * 2;
                  else
                     is_rd := false; n := 2;  a := rnd(8192) * 2;
                  end if;
               when 2 =>                                   -- the scaler
                  is_rd := rnd(10) < 6; n := 64; a := rnd(256) * 64;
               when others =>                              -- the core
                  kind := G_MODE;
                  if G_MODE = 4 then
                     kind := 1 + rnd(4);                   -- 4: reads of any length anywhere
                  end if;
                  case kind is
                     when 1 =>                             -- the old REU cache
                        k := rnd(10);
                        if k < 5 then
                           is_rd := true;  n := 8; a := rnd(16384 - 8);
                        elsif k < 8 then
                           is_rd := true;  n := 4; a := rnd(16384 - 4);
                        else
                           is_rd := false; n := 1; a := rnd(16384);
                        end if;
                     when 2 =>                             -- crt_cacher: 128-word fills of two chips
                        is_rd := true; n := 128;
                        a := 40 + rnd(2) * 4104 + rnd(32) * 128;
                     when 3 =>                             -- reu_sd: a save from an odd REU address
                        is_rd := true; n := 8; a := 1001 + rnd(1500) * 8;
                     when others =>
                        is_rd := true; n := 1 + rnd(255); a := rnd(16384 - n);
                  end case;
            end case;

            s_addr(32 * m + 31 downto 32 * m)  <= std_logic_vector(to_unsigned(base + a, 32));
            s_burst(8 * m + 7 downto 8 * m)    <= std_logic_vector(to_unsigned(n, 8));
            if is_rd then
               s_read(m) <= '1';
               loop
                  wait until rising_edge(clk);
                  exit when s_wait(m) = '0';
               end loop;
               t0 := cycles;
               s_read(m) <= '0';
               k := 0;
               while k < n loop
                  if s_rvalid(m) = '1' then
                     if s_rdata(16 * m + 15 downto 16 * m) /= model(base + a + k) then
                        fail(n_err, "master " & integer'image(m) & " word " &
                             integer'image(base + a + k) & ": got " &
                             to_hstring(s_rdata(16 * m + 15 downto 16 * m)) & ", want " &
                             to_hstring(model(base + a + k)));
                     end if;
                     k := k + 1;
                  end if;
                  if k < n then
                     wait until rising_edge(clk);
                  end if;
               end loop;
               if m = 1 then
                  n_rd    := n_rd + 1;
                  lat_sum := lat_sum + (cycles - t0);
                  if cycles - t0 > lat_max then
                     lat_max := cycles - t0;
                  end if;
               end if;
            else
               for i in 0 to n - 1 loop
                  d := std_logic_vector(to_unsigned(rnd(65536), 16));
                  k := rnd(3);
                  e := "01" when k = 0 else "10" when k = 1 else "11";
                  s_wdata(16 * m + 15 downto 16 * m) <= d;
                  s_be(2 * m + 1 downto 2 * m)       <= e;
                  s_write(m) <= '1';
                  loop
                     wait until rising_edge(clk);
                     if s_rvalid(m) = '1' then
                        fail(n_err, "a word for master " & integer'image(m) & " while it writes");
                     end if;
                     exit when s_wait(m) = '0';
                  end loop;
                  for b in 0 to 1 loop
                     if e(b) = '1' then
                        model(base + a + i)(8 * b + 7 downto 8 * b) := d(8 * b + 7 downto 8 * b);
                     end if;
                  end loop;
               end loop;
               s_write(m) <= '0';
               s_be(2 * m + 1 downto 2 * m) <= "11";
            end if;
            for i in 0 to rnd(4) loop
               wait until rising_edge(clk);
               if s_rvalid(m) = '1' then
                  fail(n_err, "a word for master " & integer'image(m) & " after its read");
               end if;
            end loop;
         end loop;
         if m = 1 then
            if n_rd > 0 then
               report "core reads " & integer'image(n_rd) & ", latency avg " &
                      integer'image(lat_sum / n_rd) & "." &
                      integer'image((lat_sum * 10 / n_rd) mod 10) & " max " &
                      integer'image(lat_max) & " clocks";
            end if;
         end if;
         m_errors(m) <= n_err;
         m_done(m)   <= true;
         wait;
      end process p_master;
   end generate g_master;

   -- Nothing reached the controller for 30000 clocks (hyperram_config waits 15000 after reset)
   p_watchdog : process (clk)
      variable idle : natural := 0;
   begin
      if rising_edge(clk) and rst = '0' and not (core_done and G_MODE /= 0) and not timer_done then
         if c_read = '1' or c_write = '1' or c_rvalid = '1' then
            idle := 0;
         else
            idle := idle + 1;
         end if;
         if idle = 30000 then
            report "stuck: read " & to_string(s_read) & " write " & to_string(s_write) &
                   " wait " & to_string(s_wait) & " rvalid " & to_string(s_rvalid) &
                   ", arbiter read " & to_string(a_read) & " wait " & to_string(a_wait) &
                   ", ctrl read " & to_string(c_read) & " wait " & to_string(c_wait) &
                   " hb_read " & to_string(hb_read) & " csn " & to_string(hb_csn)
                   severity failure;
         end if;
      end if;
   end process p_watchdog;

   p_main : process
   begin
      rst <= '1';
      wait for 10 * C_CLK;
      wait until rising_edge(clk);
      rst <= '0';
      if G_MODE = 0 then
         wait for 2 ms;
         timer_done <= true;
      else
         wait until core_done;
      end if;
      wait for 5 us;
      report "mode " & integer'image(G_MODE) & ", split " & boolean'image(G_SPLIT) &
             ": device reads " & integer'image(pieces) & ", of them the rule forbids " &
             integer'image(bad_piece) & "; errors " &
             integer'image(m_errors(0) + m_errors(1) + m_errors(2)) &
             "; clocks " & integer'image(cycles) & ", checksum " & integer'image(checksum);
      if m_errors(0) + m_errors(1) + m_errors(2) = 0 and (bad_piece = 0 or not G_SPLIT) then
         report "ALL CHECKS PASSED";
      else
         report "CHECKS FAILED" severity error;
      end if;
      running <= false;
      wait;
   end process p_main;

end architecture sim;
