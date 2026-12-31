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

--  This initialization procedure mainly initializes the PLL and
--  all derived clocks for the STM32F303.

with Ada.Unchecked_Conversion;

with Interfaces.STM32;           use Interfaces.STM32;
with Interfaces.STM32.Flash;     use Interfaces.STM32.Flash;
with Interfaces.STM32.RCC;       use Interfaces.STM32.RCC;

with System.BB.Parameters;       use System.BB.Parameters;
with System.BB.Board_Parameters; use System.BB.Board_Parameters;
with System.STM32;               use System.STM32;
with System.Machine_Reset;

procedure Setup_Pll is

   procedure Initialize_Clocks;
   procedure Reset_Clocks;

   ------------------------------
   -- Clock Tree Configuration --
   ------------------------------

   HSE_Enabled     : constant Boolean := True;  -- use high-speed ext. clock
   HSE_Bypass      : constant Boolean := False; -- don't bypass ext. resonator
   LSI_Enabled     : constant Boolean := True;  -- use low-speed internal clock

   Activate_PLL    : constant Boolean := True;

   pragma Compile_Time_Error (not (if Activate_PLL then HSE_Enabled),
                              "PLL only supported with external clock");

   -----------------------
   -- Initialize_Clocks --
   -----------------------

   procedure Initialize_Clocks
   is
      HSE      : constant Integer := Integer (HSE_Clock);
      Target   : constant Integer := Integer (Clock_Frequency);

      PREDIV_Value : Integer := 0;
      PLLMUL_Value : Integer := 0;
      Input        : Integer := 0;
      Mul          : Integer := 0;

      PLLCLKIN  : Integer := 0;
      PLLCLKOUT : Integer := 0;

      SW : constant SYSCLK_Source :=
             (if Activate_PLL then SYSCLK_SRC_PLL
              else (if HSE_Enabled then SYSCLK_SRC_HSE
                    else SYSCLK_SRC_HSI));
      SW_Value : constant UInt2 := SYSCLK_Source'Enum_Rep (SW);

      SYSCLK : Integer := 0;
      HCLK   : Integer := 0;
      PCLK1  : Integer := 0;
      PCLK2  : Integer := 0;

      function To_AHB is new Ada.Unchecked_Conversion
        (AHB_Prescaler, UInt4);
      function To_APB is new Ada.Unchecked_Conversion
        (APB_Prescaler, UInt3);

   begin

      --  Check HSE frequency range

      if HSE_Enabled then
         if HSE not in HSECLK_Range then
            System.Machine_Reset.Stop;
         end if;
      end if;

      --  Compute PLL configuration

      if Activate_PLL then

         --  Find PREDIV and PLLMUL such that:
         --
         --     (HSE / PREDIV) * PLLMUL = Clock_Frequency
         --
         --  PREDIV is 1..16.
         --  PLLMUL is 2..16.
         --  PLL output must be 16..72 MHz.

         for Div in PREDIV_Range loop
            if HSE mod Div = 0 then
               Input := HSE / Div;

               if Input /= 0 and then Target mod Input = 0 then
                  Mul := Target / Input;

                  if Mul in PLLMUL_Range then
                     PREDIV_Value := Div;
                     PLLMUL_Value := Mul;
                     exit;
                  end if;
               end if;
            end if;
         end loop;

         if PREDIV_Value = 0 or else PLLMUL_Value = 0 then
            --  No exact PREDIV/PLLMUL combination found.
            System.Machine_Reset.Stop;
         end if;

         PLLCLKIN  := HSE / PREDIV_Value;
         PLLCLKOUT := PLLCLKIN * PLLMUL_Value;

         if PLLCLKOUT not in PLLCLK_Range then
            System.Machine_Reset.Stop;
         end if;

         SYSCLK := PLLCLKOUT;

      else
         SYSCLK := (if HSE_Enabled then HSE else HSICLK);
      end if;

      if SYSCLK not in SYSCLK_Range or else SYSCLK /= Target then
         System.Machine_Reset.Stop;
      end if;

      --  Compute derived clocks

      HCLK :=
        (if not AHB_PRE.Enabled
         then SYSCLK
         else
           (case AHB_PRE.Value is
               when DIV2   => SYSCLK / 2,
               when DIV4   => SYSCLK / 4,
               when DIV8   => SYSCLK / 8,
               when DIV16  => SYSCLK / 16,
               when DIV64  => SYSCLK / 64,
               when DIV128 => SYSCLK / 128,
               when DIV256 => SYSCLK / 256,
               when DIV512 => SYSCLK / 512));

      PCLK1 :=
        (if not APB1_PRE.Enabled
         then HCLK
         else
           (case APB1_PRE.Value is
               when DIV2  => HCLK / 2,
               when DIV4  => HCLK / 4,
               when DIV8  => HCLK / 8,
               when DIV16 => HCLK / 16));

      PCLK2 :=
        (if not APB2_PRE.Enabled
         then HCLK
         else
           (case APB2_PRE.Value is
               when DIV2  => HCLK / 2,
               when DIV4  => HCLK / 4,
               when DIV8  => HCLK / 8,
               when DIV16 => HCLK / 16));

      if HCLK not in HCLK_Range
         or else PCLK1 not in PCLK1_Range
         or else PCLK2 not in PCLK2_Range
      then
         --  Invalid AHB/APB prescalers configuration.
         --  We cannot raise an exception here as the runtime is not fully
         --  initialized yet.
         System.Machine_Reset.Stop;
      end if;

      --  PWR clock enable

      RCC_Periph.APB1ENR.PWREN := 1;

      --  Reset the power interface
      RCC_Periph.APB1RSTR.PWRRST := 1;
      RCC_Periph.APB1RSTR.PWRRST := 0;

      --  Configure clocks

      if not HSE_Enabled then
         --  Setup internal clock and wait for HSI stabilisation.

         RCC_Periph.CR.HSION := 1;

         loop
            exit when RCC_Periph.CR.HSIRDY = 1;
         end loop;

      else
         --  Configure high-speed external clock, if enabled

         RCC_Periph.CR.HSEON := 1;
         RCC_Periph.CR.HSEBYP := (if HSE_Bypass then 1 else 0);

         loop
            exit when RCC_Periph.CR.HSERDY = 1;
         end loop;
      end if;

      --  Configure low-speed internal clock if enabled

      if LSI_Enabled then
         RCC_Periph.CSR.LSION := 1;

         loop
            exit when RCC_Periph.CSR.LSIRDY = 1;
         end loop;
      end if;

      --  Activate PLL if enabled

      if Activate_PLL then

         --  Disable the main PLL before configuring it
         RCC_Periph.CR.PLLON := 0;

         --  Wait until the PLL is fully stopped
         loop
            exit when RCC_Periph.CR.PLLRDY = 0;
         end loop;

         --  Configure PREDIV, PLL source, PLL multiplier and USB prescaler

         RCC_Periph.CFGR2.PREDIV := UInt4 (PREDIV_Value - 1);

         --  PLLSRC:
         --  0: HSI/2
         --  2: HSE/PREDIV
         RCC_Periph.CFGR.PLLSRC  := UInt2 (if HSE_Enabled then 2 else 0);

         --  PLLMUL:
         --  register value 0 => x2
         --  register value 1 => x3
         --  ...
         --  register value 14 => x16
         --  register value 15 => x16
         RCC_Periph.CFGR.PLLMUL  := UInt4 (if PLLMUL_Value = 16
                                     then 14
                                     else PLLMUL_Value - 2);

         --  USB clock:
         --  If PLL output is 72 MHz, divide by 1.5 to get 48 MHz.
         --  If PLL output is 48 MHz, do not divide.
         RCC_Periph.CFGR.USBPRES  := (if PLLCLKOUT = 72_000_000
                                      then 1
                                      else 0);

         --  Enable PLL and wait for lock
         RCC_Periph.CR.PLLON := 1;

         loop
            exit when RCC_Periph.CR.PLLRDY = 1;
         end loop;
      end if;

      --  Configure flash
      --  Must be done before increasing the frequency, otherwise the CPU
      --  won't be able to fetch new instructions.

      Flash_Periph.ACR :=
        (LATENCY => FLASH_Latency,
         others  => <>);

      --  Configure derived clocks

      RCC_Periph.CFGR.SW   := SW_Value;
      RCC_Periph.CFGR.HPRE := To_AHB (AHB_PRE);
      RCC_Periph.CFGR.PPRE :=
        (As_Array => True,
         Arr      => (1 => To_APB (APB1_PRE),
                      2 => To_APB (APB2_PRE)));
      --  Optional MCO configuration.
      --  HSI is selected here to avoid depending on MCOPRE, which is not
      --  available on all STM32F303 variants.
      RCC_Periph.CFGR.MCO   := MCO_Clock_Selection'Enum_Rep (MCOSEL_HSI);

      --  Wait for the system clock switch to complete

      if Activate_PLL then
         loop
            exit when RCC_Periph.CFGR.SWS =
              SYSCLK_Source'Enum_Rep (SYSCLK_SRC_PLL);
         end loop;
      else
         loop
            exit when RCC_Periph.CFGR.SWS = SW_Value;
         end loop;
      end if;
   end Initialize_Clocks;

   ------------------
   -- Reset_Clocks --
   ------------------

   procedure Reset_Clocks is
   begin
      --  Switch on high speed internal clock
      RCC_Periph.CR.HSION := 1;

      --  Reset CFGR registers
      RCC_Periph.CFGR := (others => <>);
      RCC_Periph.CFGR2 := (others => <>);
      RCC_Periph.CFGR3 := (others => <>);

      --  Reset HSEON, CSSON and PLLON bits
      RCC_Periph.CR.HSEON := 0;
      RCC_Periph.CR.CSSON := 0;
      RCC_Periph.CR.PLLON := 0;

      --  Reset HSE bypass bit
      RCC_Periph.CR.HSEBYP := 0;

      --  Disable all interrupts
      RCC_Periph.CIR := (others => <>);
   end Reset_Clocks;

begin
   Reset_Clocks;
   Initialize_Clocks;
end Setup_Pll;