------------------------------------------------------------------------------
--                                                                          --
--                         GNAT RUN-TIME COMPONENTS                         --
--                                                                          --
--          Copyright (C) 2012-2026, Free Software Foundation, Inc.         --
--                                                                          --
-- GNAT is free software;  you can  redistribute it  and/or modify it under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  GNAT is distributed in the hope that it will be useful, but WITH- --
-- OUT ANY WARRANTY;  without even the  implied warranty of MERCHANTABILITY --
-- or FITNESS FOR A PARTICULAR PURPOSE.                                     --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation.               --
--                                                                          --
-- You should have received a copy of the GNU General Public License and    --
-- a copy of the GCC Runtime Library Exception along with this program;     --
-- see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see    --
-- <http://www.gnu.org/licenses/>.                                          --
--                                                                          --
-- GNAT was originally developed  by the GNAT team at  New York University. --
-- Extensive contributions were provided by Ada Core Technologies Inc.      --
--                                                                          --
------------------------------------------------------------------------------

pragma Ada_2012; -- To work around pre-commit check?
pragma Suppress (All_Checks);

--  This initialization procedure mainly initializes the PLLs and
--  all derived clocks.

--  with Ada.Unchecked_Conversion;

with Interfaces.STM32;           use Interfaces.STM32;
with Interfaces.STM32.Flash;     use Interfaces.STM32.Flash;
with Interfaces.STM32.RCC;       use Interfaces.STM32.RCC;

--  with System.BB.Parameters;       use System.BB.Parameters;
--  with System.BB.MCU_Parameters;
--  with System.BB.Board_Parameters; --  use System.BB.Board_Parameters;
--  with System.STM32;               --  use System.STM32;
--  with System.Machine_Reset;

procedure Setup_Pll is
   procedure Initialize_Clocks;
   procedure Reset_Clocks;

   ------------------------------
   -- Clock Tree Configuration --
   ------------------------------

   HSE_Enabled     : constant Boolean := True;  -- use high-speed ext. clock
   --  HSE_Bypass      : constant Boolean := False;
   --  -- don't bypass ext. resonator
   --  LSI_Enabled     : constant Boolean := True;
   --  -- use low-speed internal clock

   Activate_PLL       : constant Boolean := True;
   --  Activate_Overdrive : constant Boolean := True;

   pragma Compile_Time_Error (not (if Activate_PLL then HSE_Enabled),
                              "PLL only supported with external clock");

   --  pragma Compile_Time_Error (Activate_PLLI2S, "not yet implemented");

   -----------------------
   -- Initialize_Clocks --
   -----------------------

   procedure Initialize_Clocks is

      --  Target configuration for STM32F303:
      --  System clock: 72 MHz (using 8 MHz HSE)
      --  AHB clock: 72 MHz
      --  APB1 clock: 36 MHz (max for this peripheral bus)
      --  APB2 clock: 72 MHz
      --  Flash latency: 2 wait states (required for >48 MHz)

      PLL_Multiplier : constant := 9;  -- HSE (8MHz) * 9 = 72MHz
      Flash_Wait_States : constant := 2;

      --  I forgot for what that stands for
      PLL_Source : constant Interfaces.STM32.UInt2 := 1;

   begin

      --  Configure flash for higher frequency operation
      Flash_Periph.ACR :=
         (LATENCY => Flash_Wait_States,
          others  => <>);

      --  Enable HSE oscillator
      RCC_Periph.CR.HSEON := 1;

      --  Wait until HSE oscillator is ready
      while RCC_Periph.CR.HSERDY = 0 loop
         null;
      end loop;

      --  Disable the PLL before configuration
      RCC_Periph.CR.PLLON := 0;

      --  Wait until PLL is fully stopped
      while RCC_Periph.CR.PLLRDY /= 1 loop
         null;
      end loop;

      --  Configure PLL:
      --  - Input: HSE (8 MHz)
      --  - VCO input: HSE/PREDIV = 8 MHz
      --  - VCO output: 8 MHz * 9 = 72 MHz
      --  - System clock: PLL output
      --  - APB1 prescaler: 2 (36 MHz max)
      --  - APB2 prescaler: 1 (72 MHz max)
      RCC_Periph.CFGR :=
         (PLLSRC  => 1,  -- PLL source = HSE. IDK how and what
          PLLMUL  => PLL_Multiplier, -- VCO multiplier
          PPRE    => (As_Array => False,
                      Val      =>
                      (Interfaces.STM32.UInt6 (1))), -- APB1 = 36 MHz
          HPRE    => 1, -- AHB = 72 MHz
          others  => <>);

      --  Enable PLL
      RCC_Periph.CR.PLLON := 1;

      --  Wait until PLL is ready
      while RCC_Periph.CR.PLLRDY /= 1 loop
         null;
      end loop;

      --  Select PLL as system clock source
      RCC_Periph.CFGR.SW := PLL_Source;

      --  Wait until the switch is complete
      while RCC_Periph.CFGR.SWS /= PLL_Source loop
         null;
      end loop;

      --  Update system clock frequencies record
      --  System_Clock_Frequencies :=
      --    (SYSCLK => 72_000_000,
      --     HCLK   => 72_000_000,
      --     PCLK1  => 36_000_000,
      --     PCLK2  => 72_000_000,
      --     others => <>);

      --  Disable HSI to save power (HSE is now active)
      RCC_Periph.CR.HSION := 1;
   end Initialize_Clocks;

   ------------------
   -- Reset_Clocks --
   ------------------

   procedure Reset_Clocks is
   begin
      --  Switch on high speed internal clock
      RCC_Periph.CR.HSION := 1;

      --  Reset CFGR regiser
      RCC_Periph.CFGR := (others => <>);

      --  Reset HSEON, CSSON and PLLON bits
      RCC_Periph.CR.HSEON := 0;
      RCC_Periph.CR.CSSON := 0;
      RCC_Periph.CR.PLLON := 0;

      --  Reset PLL configuration register
      --  RCC_Periph.PLLCFGR := (others => <>);

      --  Reset HSE bypass bit
      RCC_Periph.CR.HSEBYP := 0;

      --  Disable all interrupts
      RCC_Periph.CIR := (others => <>);
   end Reset_Clocks;

begin
   Reset_Clocks;
   Initialize_Clocks;
end Setup_Pll;