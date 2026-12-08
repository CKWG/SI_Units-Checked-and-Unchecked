------------------------------------------------------------------------------
-- Checked and Unchecked Computation with SI Units
-- Copyright (C) 2018, 2020, 2021, 2025, 2026 Christoph Karl Walter Grein
--
-- This program is free software; you can redistribute it and/or
-- modify it under the terms of the GNU General Public License
-- as published by the Free Software Foundation; either version 3
-- of the License, or any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU General Public License for more details.
--
-- You should have received a copy of the GNU General Public License
-- along with this program; if not, write to the Free Software
-- Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA  02111-1307, USA.
--
-- As a special exception,  if other files  instantiate  generics from this
-- unit, or you link this unit with other files to produce an executable,
-- this unit does not by itself cause the resulting executable to be
-- covered by the GNU General Public License.  This exception does not
-- however invalidate any other reasons why the executable file might be
-- covered by the GNU Public License.
--
-- Author's email address:
--   christ-usch.grein@t-online.de
------------------------------------------------------------------------------

with Test_Support;
use  Test_Support;

with Rational_Arithmetics;
use  Rational_Arithmetics;

with SI;
use  SI;

procedure Test_SI_Math is

  --====================================================================
  -- Author    Christoph Grein
  -- Version   2.6
  -- Date      22 November 2026
  --====================================================================
  -- Test correct dimenioning of the mathematical functions.
  -- Note: The test cannot be run with the unchecked version since
  --       dimension output is vital.
  --====================================================================
  -- History
  -- Author Version   Date    Reason for change
  --  C.G.    1.0  10.08.2018
  --  C.G.    1.1  28.09.2018 Replaced Unit_Error by Assertion_Error in
  --                          some tests (subtype Dimensionless added)
  --  C.G.    2.0  14.05.2020 Dimensions generic parameter
  --  C.G.    2.1  14.10.2021 Assertion_Error replaced by Unit_Error
  --  C.G.    2.2  16.04.2025 Output improved
  --  C.G.    2.3  22.09.2025 [UA09-009 public] fixed  in alr 2.1.0
  --                          gnat_native=15.2.1; instead use new
  --                          function SI_is_Unchecked
  --  C.G.    2.4  13.02.2026 Added test for Tan and Arctan
  --  C.G.    2.5  23.02.2026 Added test Tan, Cot and Inverses in degree
  --  C.G.    2.6  22.11.2026 Made constants constant
  --====================================================================

begin

  Test_Header (Title => "Test SI Math Functions",
               Description => "Test correct function profiles.");

  Test_Step (Title => "Assertions",
             Description => "Test that Assertion_Policy is Check.");

  Assert (Condition => not SI_is_Unchecked,
          Message   => "Assertion_Policy is Check",
          Only_Report_Error => False);

  if SI_is_Unchecked then
    Put_Line ("Switch on Assertion_Policy and use checked instantiation");
    Test_Result;
    return;
  end if;

  -----------------------------------------------------------

  Test_Step (Title => "Test ""**""",
             Description => "Exponent whole, rational, real");

  declare
    R: constant Float := 4.0;      R2: constant Float := R**2;
    N: constant Item  := 4.0*One;  N2: constant Item  := N**2;
    T: constant Time  := 4.0*"s";  T2: constant Item  := T**2;
  begin
    Assert (Condition => R2 = 16.0,
            Message   => "Real Square",
            Only_Report_Error => False);
    Assert (Condition => N2 = 16.0*One,
            Message   => "Number Square",
            Only_Report_Error => False);
    Assert (Condition => T2 = 16.0*"s**2",
            Message   => "Time Square",
            Only_Report_Error => False);
  end;
  New_Line;

  declare
    R: constant Float := 4.0;      RR: constant Float := R**(3/2);
    N: constant Item  := 4.0*"";   NR: constant Item  := N**(3/2);
    T: constant Time  := 4.0*"s";  TR: constant Item  := T**(3/2);
  begin
    Assert (Condition => RR = 4.0,
            Message   => "Real Rat (3/2=1)",
            Only_Report_Error => False);
    Assert (Condition => NR = 8.0*"",
            Message   => "Dimensionless item Rat",
            Only_Report_Error => False);
    Assert (Condition => TR = 8.0*"s**(3/2)",
            Message   => "Time Rat",
            Only_Report_Error => False);
  end;
  New_Line;

  declare
    N: constant Item := 4.0*"";  NR: constant Item := N**2.0;
  begin
    Assert (Condition => NR = 16.0*"",
            Message   => "Real square of dimensionless number",
            Only_Report_Error => False);
  end;
  New_Line;

  declare
    T: constant Time := 4.0*"s";
  begin
    Assert (Condition => T**2.0 = 16.0*One and False,
            Message   => "Real square of Time",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Real square of Time Unit_Error expected",
              Only_Report_Error => False);
  end;
  New_Line;

  declare
    T: constant Time := 4.0*"s";  T0: constant Time := 1.0*"s";
  begin
  --Assert (Condition => (T/T0)**2.0 = 16.0,   should this be included in SI
  --        Message   => "Number Real",        (dimensionless = real): NO!
  --        Only_Report_Error => False);
    Assert (Condition => (T/T0)**2.0 = 16.0*"",
            Message   => "Dimensionless fraction real square",
            Only_Report_Error => False);
  end;

  ----------------------------------------------------------

  Test_Step (Title => "Test Exp, Log",
             Description => "Arguments must be dimensionless");

  declare
    Eps: constant Item := 1.0E-6*"";
  begin
    Assert (Condition => Exp (One) = e*"",
            Message   => "Exp 1",
            Only_Report_Error => False);
    Assert (Condition => abs (Log (One*e) - One) <= Eps,
            Message   => "Log e",
            Only_Report_Error => False);
  end;
  New_Line;

  begin
    Assert (Condition => Exp (1.0*"m") = One,  -- result irrelevant
            Message   => "Exp for dimensioned item",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Exp for dimensioned item Unit_Error expected",
              Only_Report_Error => False);
  end;
  New_Line;

  begin
    Assert (Condition => Log (1.0*"N") = One,  -- result irrelevant
            Message   => "Log for dimensioned item",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Log for dimensioned item Unit_Error expected",
              Only_Report_Error => False);
  end;
  New_Line;

  begin
    Assert (Condition => Log (10.0*"s", 10.0*One) = One,  -- result irrelevant
            Message   => "Based Log for dimensioned item",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Based Log for dimensioned item Unit_Error expected",
              Only_Report_Error => False);
  end;
  New_Line;

  begin
    Assert (Condition => Log (10.0*"", 10.0*"s") = One,  -- result irrelevant
            Message   => "Log for dimensioned base",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Log for dimensioned base Unit_Error expected",
              Only_Report_Error => False);
  end;
  New_Line;

  begin
    Assert (Condition => Log (10.0*"s", 10.0*"s") = One,  -- result irrelevant
            Message   => "Log for dimensioned item and base",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Log for dimensioned item and base Unit_Error expected",
              Only_Report_Error => False);
  end;
  New_Line;

  ----------------------------------------------------------

  Test_Step (Title => "Test Sin and Arcsin",
             Description => "Arguments and results must be dimensioned correctly.");

  Assert (Condition => Sin ((Pi/2.0)*"rad") = One,
          Message   => "Sin rad",
          Only_Report_Error => False);
  Assert (Condition => Sin ((Pi/2.0)*One) = One,
          Message   => "Sin One",
          Only_Report_Error => False);
  Assert (Condition => Arcsin (One) = (Pi/2.0)*"rad",
          Message   => "Arcsin One",
          Only_Report_Error => False);

  begin
    Assert (Condition => Sin (2.0*"V") = One and False,  -- result irrelevant
            Message   => "Sin for dimensioned item",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Sin for dimensioned item Unit_Error expected",
              Only_Report_Error => False);
  end;

  Assert (Condition => Sin (2.0*"V", Cycle => 8.0*"V") = One,
          Message   => "Sin correctly dimensioned",
          Only_Report_Error => False);
  Assert (Condition => Arcsin (One, Cycle => 8.0*"V") = 2.0*"V",
          Message   => "Arcsin correctly dimensioned",
          Only_Report_Error => False);

  begin
    Assert (Condition => Sin (2.0*"V", Cycle => 8.0*"C") = One and False,  -- result irrelevant
            Message   => "Sin incorrectly dimensioned",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Sin incorrectly dimensioned Unit_Error expected",
              Only_Report_Error => False);
  end;

  Assert (Condition => Arcsin (One, Cycle => 8.0*"V") /= 2.0*"rad",  -- result irrelevant
          Message   => "Arcsin incorrectly dimensioned",
          Only_Report_Error => False);

  ----------------------------------------------------------

  Test_Step (Title => "Test Hyperbolic Sin",
             Description => "Argument must be dimensionless");

  begin
    Assert (Condition => Sinh (8.0*"V") = One,  -- result irrelevant
            Message   => "Sinh dimensioned",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Sinh dimensioned Unit_Error expected",
              Only_Report_Error => False);
  end;

  ----------------------------------------------------------

  Test_Step (Title => "Test Tan and Arctan",
             Description => "Arguments and results must be correctly dimensioned.");

  Assert (Condition => Tan ((Pi/4.0)*"rad") = One,
          Message   => "Tan rad",
          Only_Report_Error => False);
  Assert (Condition => Tan ((Pi/4.0)*One) = One,
          Message   => "Tan One",
          Only_Report_Error => False);
  Assert (Condition => Arctan (One) = (Pi/4.0)*"rad",
          Message   => "Arctan One",
          Only_Report_Error => False);

  begin
    Assert (Condition => Tan (2.0*"V") = One and False,  -- result irrelevant
            Message   => "Tan for dimensioned item",
            Only_Report_Error => False);
  exception
    when Unit_Error =>
      Assert (Condition => True,
              Message   => "Tan for dimensioned item Unit_Error expected",
              Only_Report_Error => False);
  end;

  Assert (Condition => Arctan (2.0*"V", 2.0*"V") = (Pi/4.0)*"rad",
          Message   => "Arctan correctly dimensioned",
          Only_Report_Error => False);
  Assert (Condition => Arctan (2.0*"V", 2.0*"V", Cycle => 8.0*"m") = 1.0*"m",
          Message   => "Arctan correctly dimensioned",
          Only_Report_Error => False);

  ----------------------------------------------------------

  Test_Step (Title => "Test Tan, Cot and Inverses",
             Description => "Beware of doing this: Use Dimensionless as a surrogate for Degree.");

  declare
    subtype Degree is Dimensionless;
    Deg   : constant Degree :=   1.0*"";
    Right : constant Degree :=  90.0*"";
    Circle: constant Degree := 360.0*Deg;
    Alpha : constant Degree :=  30.0*Deg;
    Beta  : constant Degree :=  60.0*Deg;
    TA    : constant Dimensionless := Tan (Alpha, Cycle => Circle);
    CB    : constant Dimensionless := Cot (Beta , Cycle => Circle);
    ATA   : constant Degree := Arctan (TA, Cycle => Circle);
    ACB   : constant Degree := Arccot (CB, Cycle => Circle);
  begin
    Assert (Condition => abs (TA - CB) < 1.0E-7*"",
            Message   => "Cot complement of Tan: " & TA'Image,
            Only_Report_Error => False);
    Assert (Condition => abs (ATA - (Right - ACB)) < 1.0E-5*"",
            Message   => "Arccot complement of Arctan: " & ACB'Image & "°",
            Only_Report_Error => False);
  end;

  ----------------------------------------------------------

  Test_Result;

end Test_SI_Math;
