----------------------------------------------------------------------------------
-- Commodore 128 for MEGA65
--
-- tb_avm_cache_rand: avm_cache.vhd under the REU's traffic (reu_mapper.vhd): single-word
-- reads and writes at random addresses and in runs, up to two reads in flight (a prefetch,
-- then the real read), against a memory with random latency and waitrequest.
--
-- Checks: each read answers the word as memory holds it after the writes before it, in the
-- order asked; no read burst runs from inside an 8-word half-page into the next or across a
-- 512-word row (R3's chip may insert latency there, hyperram_ctrl.vhd); every read gets its
-- answer.
--
-- done by Jeff Flitton in 2026 and licensed under GPL v3
----------------------------------------------------------------------------------

library ieee;
use ieee.std_logic_1164.all;
use ieee.numeric_std.all;
use ieee.math_real.all;

entity tb_avm_cache_rand is
   generic (
      G_SEED  : positive := 1;
      G_STEPS : natural  := 200000
   );
end entity tb_avm_cache_rand;

architecture sim of tb_avm_cache_rand is

   constant C_CLK   : time := 10 ns;
   constant C_WORDS : natural := 2048;

   signal clk       : std_logic := '0';
   signal rst       : std_logic := '1';
   signal running   : boolean := true;

   signal s_wait    : std_logic;
   signal s_write   : std_logic := '0';
   signal s_read    : std_logic := '0';
   signal s_addr    : std_logic_vector(31 downto 0) := (others => '0');
   signal s_wdata   : std_logic_vector(15 downto 0) := (others => '0');
   signal s_be      : std_logic_vector(1 downto 0) := "11";
   signal s_rdata   : std_logic_vector(15 downto 0);
   signal s_rvalid  : std_logic;

   signal m_wait    : std_logic := '0';
   signal m_write   : std_logic;
   signal m_read    : std_logic;
   signal m_addr    : std_logic_vector(31 downto 0);
   signal m_wdata   : std_logic_vector(15 downto 0);
   signal m_be      : std_logic_vector(1 downto 0);
   signal m_burst   : std_logic_vector(7 downto 0);
   signal m_rdata   : std_logic_vector(15 downto 0) := (others => '0');
   signal m_rvalid  : std_logic := '0';

   -- the client's answers in order: expected words, filled when a read is taken
   type t_exp is array (0 to 15) of std_logic_vector(15 downto 0);
   signal exp_q     : t_exp;
   signal taken_s   : natural := 0;     -- reads the cache took
   signal errors    : natural := 0;
   signal answered  : natural := 0;
   signal crossings : natural := 0;
   signal fills     : natural := 0;

   type t_mem is array (0 to C_WORDS - 1) of std_logic_vector(15 downto 0);

   function init_mem return t_mem is
      variable m : t_mem;
   begin
      for i in m'range loop
         m(i) := std_logic_vector(to_unsigned((i * 7 + 3) mod 65536, 16));
      end loop;
      return m;
   end function init_mem;

begin

   clk <= not clk after C_CLK / 2 when running;

   i_dut : entity work.avm_cache
      generic map (
         G_CACHE_SIZE   => 8,
         G_ADDRESS_SIZE => 32,
         G_DATA_SIZE    => 16
      )
      port map (
         clk_i                 => clk,
         rst_i                 => rst,
         inval_i               => '0',
         s_avm_waitrequest_o   => s_wait,
         s_avm_write_i         => s_write,
         s_avm_read_i          => s_read,
         s_avm_address_i       => s_addr,
         s_avm_writedata_i     => s_wdata,
         s_avm_byteenable_i    => s_be,
         s_avm_burstcount_i    => x"01",
         s_avm_readdata_o      => s_rdata,
         s_avm_readdatavalid_o => s_rvalid,
         m_avm_waitrequest_i   => m_wait,
         m_avm_write_o         => m_write,
         m_avm_read_o          => m_read,
         m_avm_address_o       => m_addr,
         m_avm_writedata_o     => m_wdata,
         m_avm_byteenable_o    => m_be,
         m_avm_burstcount_o    => m_burst,
         m_avm_readdata_i      => m_rdata,
         m_avm_readdatavalid_i => m_rvalid
      );

   -- memory: takes a request when m_wait is low, answers a read's words in order after a
   -- random latency, with random one-clock gaps; random waitrequest
   p_mem : process (clk)
      variable mem          : t_mem := init_mem;
      type t_q is array (0 to 255) of std_logic_vector(15 downto 0);
      variable q_data       : t_q;
      variable q_head, q_n  : natural := 0;
      variable delay        : natural := 0;
      variable s1, s2       : positive := G_SEED + 17;
      variable r            : real;
      variable a            : natural;
   begin
      if rising_edge(clk) then
         m_rvalid <= '0';
         if delay > 0 then
            delay := delay - 1;
         elsif q_n > 0 then
            uniform(s1, s2, r);
            if r > 0.15 then
               m_rdata  <= q_data(q_head);
               m_rvalid <= '1';
               q_head   := (q_head + 1) mod 256;
               q_n      := q_n - 1;
            end if;
         end if;
         if m_wait = '0' and m_read = '1' then
            a := to_integer(unsigned(m_addr));
            if (a mod 8 /= 0 and (a mod 8) + to_integer(unsigned(m_burst)) > 8) or
               (a mod 512) + to_integer(unsigned(m_burst)) > 512 then
               report "a read burst the chip may pause in: word " & integer'image(a) & ", " &
                      integer'image(to_integer(unsigned(m_burst))) & " words" severity error;
               crossings <= crossings + 1;
            end if;
            fills <= fills + 1;
            for k in 0 to to_integer(unsigned(m_burst)) - 1 loop
               q_data((q_head + q_n) mod 256) := mem((a + k) mod C_WORDS);
               q_n := q_n + 1;
            end loop;
            if q_n = to_integer(unsigned(m_burst)) then
               uniform(s1, s2, r);
               delay := 2 + integer(r * 12.0);
            end if;
         end if;
         if m_wait = '0' and m_write = '1' then
            a := to_integer(unsigned(m_addr)) mod C_WORDS;
            for b in 0 to 1 loop
               if m_be(b) = '1' then
                  mem(a)(8 * b + 7 downto 8 * b) := m_wdata(8 * b + 7 downto 8 * b);
               end if;
            end loop;
         end if;
         uniform(s1, s2, r);
         if r < 0.2 then m_wait <= '1'; else m_wait <= '0'; end if;
      end if;
   end process p_mem;

   -- answers: each one must be the next expected word
   p_check : process (clk)
      variable q    : t_exp;
      variable head : natural := 0;
   begin
      if rising_edge(clk) then
         if s_rvalid = '1' then
            if answered >= taken_s then
               report "an answer nobody asked for" severity error;
               errors <= errors + 1;
            elsif s_rdata /= exp_q(head) then
               report "read answered " & to_hstring(s_rdata) & ", memory holds " &
                      to_hstring(exp_q(head)) severity error;
               errors <= errors + 1;
            end if;
            head := (head + 1) mod 16;
            answered <= answered + 1;
         end if;
      end if;
   end process p_check;

   p_client : process
      -- the memory as the client's reads must see it: written when the cache takes the write
      variable model   : t_mem := init_mem;
      variable s1, s2  : positive := G_SEED;
      variable r       : real;
      variable a       : natural := 0;
      variable tail    : natural := 0;
      variable taken   : natural := 0;
      variable is_rd   : boolean;
      variable second  : boolean;
      variable wd      : std_logic_vector(15 downto 0);
      variable be      : std_logic_vector(1 downto 0);

      procedure rnd(n : natural; v : out natural) is
      begin
         uniform(s1, s2, r);
         v := integer(floor(r * real(n)));
      end procedure rnd;

      -- one request, held until the cache takes it
      procedure request(rd : boolean; adr : natural; d : std_logic_vector(15 downto 0);
                        e : std_logic_vector(1 downto 0)) is
      begin
         s_addr <= std_logic_vector(to_unsigned(adr, 32));
         s_wdata <= d;
         s_be    <= e;
         if rd then s_read <= '1'; else s_write <= '1'; end if;
         loop
            wait until rising_edge(clk);
            exit when s_wait = '0';
         end loop;
         if rd then
            exp_q(tail) <= model(adr);
            tail := (tail + 1) mod 16;
            taken := taken + 1;
            taken_s <= taken;
         else
            for b in 0 to 1 loop
               if e(b) = '1' then
                  model(adr)(8 * b + 7 downto 8 * b) := d(8 * b + 7 downto 8 * b);
               end if;
            end loop;
         end if;
         s_read  <= '0';
         s_write <= '0';
      end procedure request;

      variable n, k : natural;
   begin
      rst <= '1';
      wait for 5 * C_CLK;
      wait until rising_edge(clk);
      rst <= '0';
      for step in 1 to G_STEPS loop
         -- the REU's next address: mostly the next byte's word, sometimes anywhere
         rnd(100, n);
         if n < 60 then
            a := (a + 1) mod C_WORDS;
         elsif n < 70 then
            null;
         else
            rnd(C_WORDS, a);
         end if;
         rnd(100, n);
         is_rd := n < 75;
         rnd(100, n);
         second := is_rd and n < 30;           -- a prefetch, then the real read elsewhere
         rnd(65536, k);
         wd := std_logic_vector(to_unsigned(k, 16));
         rnd(3, k);
         be := "01" when k = 0 else "10" when k = 1 else "11";
         request(is_rd, a, wd, be);
         if second then
            rnd(C_WORDS, a);
            request(true, a, x"0000", "11");
         end if;
         -- wait for every answer before a write, as the REU does
         rnd(100, n);
         if not is_rd or n < 50 then
            while answered < taken loop
               wait until rising_edge(clk);
            end loop;
         end if;
         rnd(4, n);
         for i in 1 to n loop
            wait until rising_edge(clk);
         end loop;
      end loop;
      for i in 1 to 200 loop
         wait until rising_edge(clk);
      end loop;
      if answered /= taken then
         report integer'image(taken - answered) & " reads never answered" severity error;
      end if;
      report "reads " & integer'image(taken) & ", fills " & integer'image(fills) &
             ", crossings " & integer'image(crossings) & ", errors " & integer'image(errors);
      if errors = 0 and crossings = 0 and answered = taken then
         report "ALL CHECKS PASSED";
      else
         report "CHECKS FAILED" severity error;
      end if;
      running <= false;
      wait;
   end process p_client;

end architecture sim;
