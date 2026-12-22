------------------------------------------------------------------------------
-- Checked and Unchecked Computation with SI Units
-- Copyright (C) 2002, 2005, 2018, 2020, 2025, 2026
--               Christoph Karl Walter Grein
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

with Ada.Numerics.Discrete_Random;

with SI.Poly;
use  SI.Poly, SI;

with Test_Support;
use  Test_Support;

procedure Test_SI_Poly is

  --====================================================================
  -- Author    Christoph Grein
  -- Version   5.1
  -- Date      22 December 2026
  --====================================================================
  -- Test polynomials, linear regression and interpolation.
  --====================================================================
  -- History
  -- Author Version   Date    Reason for change
  --  C.G.    1.0  19.05.1999
  --  C.G.    2.0  26.07.2002 Adapted to SI package
  --  C.G.    2.1  15.11.2005 Renamed from Test_Polynomial_Numerics to
  --                          Test_Unconstrained_Polynomial_Numerics
  --  C.G.    3.0  26.08.2018 Unit strings
  --  C.G.    4.0  14.05.2020 Dimensions generic parameter
  --  C.G.    5.0  16.10.2025 'Image redefined
  --  C.G.    5.1  22.12.2026 New steps for empty or wrong samples
  --====================================================================

begin

  Test_Header (Title       => "Test Polynomial_Numerics",
               Description => "Polynomials and linear regression and interpolation.");

  -----------------------------------------------------------------------
  Test_Step (Title       => "Test Polynomial",
             Description => "A polynomial of degree six is partly factored.");

  declare
    Coeff: constant Coefficients := (3 => 6.0*"m/s**3", 4 => -5.0*"m/s**4", 5 => -2.0*"m/s**5", 6 => 1.0*"m/s**6");
    Exp  : constant Sample       := ((-2.0*"s",   0.0*"m"),
                                     (-1.0*"s",  -8.0*"m"),
                                     ( 0.0*"s",   0.0*"m"),
                                     ( 1.0*"s",   0.0*"m"),
                                     ( 2.0*"s", -32.0*"m"),
                                     ( 3.0*"s",   0.0*"m"));
  begin
    for E of Exp loop
      Assert (Condition => Polynomial (Coeff, E.X) = E.Y,
              Message   => E.X'Image & " => " & E.Y'Image,
              Only_Report_Error => False);
      Assert (Condition => Polynomial (Coeff, E.X) = (E.X + 2.0*"s") * E.X**3 * (E.X - 1.0*"s") * (E.X - 3.0*"s") * (1.0*"m/s**6"),
              Message   => "   factored",
              Only_Report_Error => False);
    end loop;
  end;

  -----------------------------------------------------------------------
  Test_Step (Title       => "Short Linear_Regression table",
             Description => "A too short table raises Sample_Error.");

  declare
    Too_Short: constant Sample := (27 => (1.0*"Ml",  0.0*"h"));
  begin
    declare
      Coeff: Coefficients renames Linear_Regression (Too_Short);
    begin
      Assert (Condition => False,
              Message   => "Sample_Error expected",
              Only_Report_Error => False);
    end;
  exception
    when Sample_Error =>
      Assert (Condition => True,
              Message   => "Sample_Error expected",
              Only_Report_Error => False);
  end;

  -----------------------------------------------------------------------
  Test_Step (Title       => "Test Linear Regression",
             Description => "Take points from a linear function and check that it is reproduced.");

  declare
    SL: constant Straight_Line := (0 => 5.0*"m", 1 => -2.0*"m/s");
    function Line (T: Time) return Length is (Polynomial (SL, T));
    subtype Index is Positive range 1 .. 10;
    S: Sample (Index);  -- need not be monotonic, so scatter values
    package Scatter is new Ada.Numerics.Discrete_Random (Index);
    Gen: Scatter.Generator;
    function On_Line (R: Float) return Pair is (R*"s", Line (R*"s"));
  begin
    for I in S'Range loop
      S (I) := On_Line (Float (Scatter.Random (Gen)));
    end loop;
    declare
      Coeff: Coefficients renames Linear_Regression (S);
    begin
      Assert (Condition => SL = Coeff,
              Message   => Coeff (0)'Image & ' ' & Coeff (1)'Image,
              Only_Report_Error => False);
    end;
  end;

  -----------------------------------------------------------------------
  Test_Step (Title       => "Undefined Interpolation_Table",
             Description => "An undefined table raises Sample_Error.");

  declare
    Inter : Interpolation_Table (1);
    Result: Item;
  begin
    Result := Linear_Interpolation (Inter, 1.0*"");
    Assert (Condition => False,
            Message   => "Sample_Error expected",
            Only_Report_Error => False);
  exception
    when Sample_Error =>
      Assert (Condition => True,
              Message   => "Sample_Error expected",
              Only_Report_Error => False);
  end;

  -----------------------------------------------------------------------
  Test_Step (Title       => "Short Interpolation_Table",
             Description => "A table with less than two pairs raises Sample_Error.");

  declare
    Too_Short: constant Sample := (27 => (1.0*"Ml",  0.0*"h"));
  begin
    declare
      Inter : Interpolation_Table := Define (Too_Short);
      Result: Item;
    begin
      Result := Linear_Interpolation (Inter, 0.0*"ML");
      Assert (Condition => False,
              Message   => "Sample_Error expected",
              Only_Report_Error => False);
    end;
  exception
    when Sample_Error =>
      Assert (Condition => True,
              Message   => "Sample_Error expected",
              Only_Report_Error => False);
  end;

  -----------------------------------------------------------------------
  Test_Step (Title       => "Nonmonotonic Interpolation_Table",
             Description => "Table must raise Sample_Error.");

  declare
    Trough: constant Sample := (( 1.0*"s",  0.0*"m"  ),
                                (-2.0*"s",  1.0*"hm" ),
                                (-1.5*"s", -7.0*"dam"));
  begin
    declare
      Inter : Interpolation_Table := Define (Trough);
      Result: Item;
    begin
      Result := Linear_Interpolation (Inter, 0.0*"Ml");  -- wrong unit is irrelevant
      Assert (Condition => False,
              Message   => "Trough: Sample_Error expected",
              Only_Report_Error => False);
    end;
  exception
    when Sample_Error =>
      Assert (Condition => True,
              Message   => "Trough: Sample_Error expected",
              Only_Report_Error => False);
  end;

  declare
    Knoll: constant Sample := (( 1.0*"s",  0.0*"m"  ),
                               ( 5.0*"s",  1.0*"hm" ),
                               (-1.0*"s", -7.0*"dam"));
  begin
    declare
      Inter : Interpolation_Table := Define (Knoll);
      Result: Item;
    begin
      Result := Linear_Interpolation (Inter, 0.0*"ML");  -- wrong unit is irrelevant
      Assert (Condition => False,
              Message   => "Knoll: Sample_Error expected",
              Only_Report_Error => False);
    end;
  exception
    when Sample_Error =>
      Assert (Condition => True,
              Message   => "Knoll: Sample_Error expected",
              Only_Report_Error => False);
  end;

  -----------------------------------------------------------------------
  Test_Step (Title       => "Test linear interpolation",
             Description => "Check that expected values are returned.");

  declare
    Given : constant Sample := (( 1.0*"s",  0.0*"m"),
                                ( 0.0*"s",  1.0*"m"),
                                (-1.0*"s",  1.0*"m"),
                                (-2.0*"s",  2.0*"m"),
                                (-3.0*"s",  0.0*"m"),
                                (-4.0*"s",  0.0*"m"));
    Expect: constant Sample := (( 2.0*"s", -1.0*"m"),
                                ( 1.0*"s",  0.0*"m"),
                                ( 0.5*"s",  0.5*"m"),
                                ( 0.0*"s",  1.0*"m"),
                                (-0.5*"s",  1.0*"m"),
                                (-1.0*"s",  1.0*"m"),
                                (-1.5*"s",  1.5*"m"),
                                (-2.0*"s",  2.0*"m"),
                                (-2.5*"s",  1.0*"m"),
                                (-3.0*"s",  0.0*"m"),
                                (-3.5*"s",  0.0*"m"),
                                (-4.0*"s",  0.0*"m"),
                                (-4.5*"s",  0.0*"m"));
    Inter: constant Interpolation_Table := Define (Given);
  begin
    for E of Expect loop
      Assert (Condition => Linear_Interpolation (Inter, E.X) = E.Y,
              Message   => E.X'Image & " => " & E.Y'Image & "   OK",
              Only_Report_Error => False);
    end loop;
  end;

  -----------------------------------------------------------------------
  Test_Result;

end Test_SI_Poly;
