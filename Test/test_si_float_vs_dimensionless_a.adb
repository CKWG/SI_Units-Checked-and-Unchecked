------------------------------------------------------------------------------
-- Checked and Unchecked Computation with SI Units
-- Copyright (C) 2026 Christoph Karl Walter Grein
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

with Ada.Text_IO;
use  Ada.Text_IO;

with Float_Text_IO, Elementary_Functions;
use  Float_Text_IO, Elementary_Functions;
with SI, SI.IO;
use  SI, SI.IO;

with Test_Support;
use  Test_Support;

procedure Test_SI_Float_vs_Dimensionless_A is

  --====================================================================
  -- Author    Christoph Grein
  -- Version   1.0
  -- Date      14 December 2026
  --====================================================================
  -- The result of reading a pure floating point number depends on the
  -- IO library used.
  -- Read a line like "1.0*rad" once as a floating point number,
  -- once as a dimensioned angle.
  -- Also show use of Sin as a floating point operation and as an
  -- operation on an angle.
  -- Except for the context clauses there is no difference in the code
  -- between Test_SI_Float_vs_Dimensionless
  -- and     Test_SI_Float_vs_Dimensionless_A.
  --====================================================================
  -- History
  -- Author Version   Date    Reason for change
  --  C.G.    1.0  14.12.2026 Alternative instantiation to Big_Bang
  --====================================================================

  File: File_Type;

begin

  Test_Header (Title => "Test reading Float versus Dimensionless",
               Description => "Result of reading pure numbers depends on the IO library used.");

  -- Create file to read:

  Create (File, Out_File);

  Put (File, Pi/2.0*"rad", Dim => "rad");

  Reset (File, In_File);

  -----------------------------------------------------------

  Test_Step (Title => "Read Float from File",
             Description => "Read as Float, Unit string remains unread.");

  declare
    F: Float;
    S: String (1 .. 5);
    L: Natural;
  begin
    Get (File, F);
    Assert (Condition => abs (F - Pi/2.0) < 1.0**(-Float'Digits),
            Message   => "Float read correctly",
            Only_Report_Error => False);
    Get_Line (File, S, L);
    Assert (Condition => S (1 .. L) = "*rad",
            Message   => "Unit remains unread",
            Only_Report_Error => False);
    Assert (Condition => Sin (F) = 1.0,
            Message   => "Float Sin",
            Only_Report_Error => False);
  end;

  Reset (File, In_File);

  -----------------------------------------------------------

  Test_Step (Title => "Read Item from File",
             Description => "Read as Angle, Unit string is read.");

  declare
    A: Angle;
  begin
    Get (File, A);
    Assert (Condition => abs (A - (Pi/2.0)*"rad") < 1.0**(-Float'Digits)*"rad",
            Message   => "Radian read correctly",
            Only_Report_Error => False);
    Assert (Condition => End_Of_Line (File),
            Message   => "Unit is read",
            Only_Report_Error => False);
    Assert (Condition => Sin (A) = 1.0*"",
            Message   => "Angle Sin",
            Only_Report_Error => False);
  end;

  Close (File);
  -----------------------------------------------------------

  Test_Result;

end Test_SI_Float_vs_Dimensionless_A;
