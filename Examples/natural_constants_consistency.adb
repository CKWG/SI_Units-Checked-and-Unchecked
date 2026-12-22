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
-- Author's hemail address:
--   Christ-Usch.Grein@T-Online.de
------------------------------------------------------------------------------

with Ada.Text_IO;
use  Ada.Text_IO;

with Big_Bang;

procedure Natural_Constants_Consistency is

  --====================================================================
  -- Author    Christoph Grein
  -- Version   1.0
  -- Date      21 December 2026
  --====================================================================
  -- Nist publishes the newest values of natural constants.
  -- Some of them like speed of light are defined as fixed values and
  -- used as fundaments for the definition of the SI units of measure-
  -- ment.
  -- From those, other constants are derived. Is the published value
  -- consistent with the derivation formula?
  -- Still others depend on measurement accuracy.
  -- This program compares those derived values in SI.Natural_Constants
  -- with the published ones.
  --====================================================================
  -- History
  -- Author Version   Date    Reason for change
  --  C.G.    1.0  21.12.2026
  --====================================================================

  use Big_Bang;
  use Universe;
  use Real_IO;
  use SI, SI_IO;
  use Natural_Constants;

  package CODATA is
    M_Elektron  : constant Float_18      :=   5.485_799_090_441E-4;  -- mass unit Dalton resp. u is not implemented
    E_Electron  : constant Energy        :=   0.510_998_950_69*"MeV";
    M_Proton    : constant Float_18      :=   1.007_276_466_621;  -- Dalton
    E_Proton    : constant Energy        := 938.272_088_16*"MeV";
    Ratio_P_E   : constant Item          :=   1_836.152_673_426*"";
    Mu_0        : constant Item          :=   1.256_637_061_27E-06*"H/m";
    Eps_0       : constant Item          :=   8.854_187_818_8E-12*"F/m";
    Alpha       : constant Dimensionless :=   7.297_352_564_3E-3*"";
    Inv_Alpha   : constant Dimensionless := 137.035_999_177*"";
    Gas_Constant: constant Item          :=   8.314_462_618*"J/(mol*K)";
    Sigma       : constant Item          :=   5.670_374_419E-8*"W/(m**2*K**4)";
  end CODATA;

begin

  Put_Line ("Electron    Rest Energy");
  Put ("CODATA   ");
  Put (CODATA.E_Electron   , Aft => 12, Exp => 0, Dim => "MeV", Pad => 1, Unit => 3);  New_Line;
  Put ("Derived  ");
  Put (Electron_Mass * c**2, Aft => 12, Exp => 0, Dim => "MeV", Pad => 1, Unit => 3);  New_Line;
  Put ("Delta    ");
  Put (abs (Electron_Mass*c**2 - CODATA.E_Electron), Aft => 12, Exp => 0, Dim => "MeV", Pad => 1, Unit => 3);  New_Line;
  Put_Line ("          Mass in Dalton");
  Put ("CODATA   ");
  Put (CODATA.M_Elektron     , Aft => 12, Exp => 0);  Put_Line ("   u");
  Put ("Derived  ");
  Put (Electron_Mass / Dalton, Aft => 12, Exp => 0);  Put_Line ("   u");
  Put ("Delta    ");
  Put (Value (Electron_Mass / Dalton) - CODATA.M_Elektron, Aft => 12, Exp => 0);  Put_Line ("   u");
  New_Line;
  Put_Line ("Proton       Rest Energy");
  Put ("CODATA   ");
  Put (CODATA.E_Proton   , Fore => 3, Aft => 12, Exp => 0, Dim => "MeV", Pad => 1, Unit => 3);  New_Line;
  Put ("Derived  ");
  Put (Proton_Mass * c**2, Fore => 3, Aft => 12, Exp => 0, Dim => "MeV", Pad => 1, Unit => 3);  New_Line;
  Put ("Delta    ");
  Put (abs (Proton_Mass*c**2 - CODATA.E_Proton), Fore => 3, Aft => 12, Exp => 0, Dim => "MeV", Pad => 1, Unit => 3);  New_Line;
  Put_Line ("           Mass in Dalton");
  Put ("CODATA   ");
  Put (CODATA.M_Proton     , Fore => 3, Aft => 12, Exp => 0);  Put_Line ("   u");
  Put ("Derived  ");
  Put (Proton_Mass / Dalton, Fore => 3, Aft => 12, Exp => 0);  Put_Line ("   u");
  Put ("Delta    ");
  Put (abs (Value (Proton_Mass / Dalton) - CODATA.M_Proton), Fore => 3, Aft => 12, Exp => 0);  Put_Line ("   u");
  New_Line;
  Put_Line ("Mass Ratio Proton/Elektron");
  Put ("CODATA   ");
  Put (CODATA.Ratio_P_E, Fore => 4, Aft => 12, Exp => 0);  New_Line;
  Put ("Derived  ");
  Put (Ratio_mp_me     , Fore => 4, Aft => 12, Exp => 0);  New_Line;
  Put ("Delta    ");
  Put (abs (Ratio_mp_me - CODATA.Ratio_P_E), Fore => 4, Aft => 12, Exp => 0);  New_Line (2);

  Put_Line ("Permittivity");
  Put ("CODATA   ");
  Put (CODATA.Mu_0, Fore => 2, Aft => 12, Exp => 0, Dim => "uH/m");  New_Line;
  Put ("Derived  ");
  Put (Mu_0       , Fore => 2, Aft => 12, Exp => 0, Dim => "uH/m");  New_Line;
  Put ("Delta    ");
  Put (abs (Mu_0 - CODATA.Mu_0), Fore => 2, Aft => 12, Exp => 0, Dim => "uH/m");  New_Line;
  New_Line;
  Put_Line ("Permeability");
  Put ("CODATA   ");
  Put (CODATA.Eps_0, Fore => 2, Aft => 12, Exp => 0, Dim => "pF/m");  New_Line;
  Put ("Derived  ");
  Put (Eps_0       , Fore => 2, Aft => 12, Exp => 0, Dim => "pF/m");  New_Line;
  Put ("Delta    ");
  Put (abs (Eps_0 - CODATA.Eps_0), Fore => 2, Aft => 12, Exp => 0, Dim => "pF/m");  New_Line (2);

  Put_Line ("Alpha");
  Put ("CODATA   ");
  Put (CODATA.Alpha, Fore => 2, Aft => 12, Exp => 1);  New_Line;
  Put ("Derived  ");
  Put (Alpha       , Fore => 2, Aft => 12, Exp => 1);  New_Line;
  Put ("Delta    ");
  Put (abs (Alpha - CODATA.Alpha)*1.0E+3, Fore => 2, Aft => 12, Exp => 0);  Put_Line ("E-3");
  Put_Line ("Inv Alpha");
  Put ("CODATA   ");
  Put (CODATA.Inv_Alpha, Fore => 3, Aft => 12, Exp => 0);  New_Line;
  Put ("Derived  ");
  Put (1.0/Alpha       , Fore => 3, Aft => 12, Exp => 0);  New_Line;
  Put ("Delta    ");
  Put (abs (1.0/Alpha - CODATA.Inv_Alpha), Fore => 3, Aft => 12, Exp => 0);  New_Line (2);

  Put_Line ("Gas_Constant");
  Put ("CODATA   ");
  Put (CODATA.Gas_Constant, Fore => 2, Aft => 12, Exp => 0, Dim => "J/(mol*K)");  New_Line;
  Put ("Derived  ");
  Put (Gas_Constant       , Fore => 2, Aft => 12, Exp => 0, Dim => "J/(mol*K)");  New_Line;
  Put ("Delta    ");
  Put (abs (Gas_Constant - CODATA.Gas_Constant), Fore => 2, Aft => 12, Exp => 0, Dim => "J/(mol*K)");  New_Line (2);

  Put_Line ("Sigma");
  Put ("CODATA   ");
  Put (CODATA.Sigma, Fore => 2, Aft => 12, Exp => 2, Dim => "W/(m**2*K**4)");  New_Line;
  Put ("Derived  ");
  Put (Sigma       , Fore => 2, Aft => 12, Exp => 2, Dim => "W/(m**2*K**4)");  New_Line;
  Put ("Delta    ");
  Put (Value (abs (Sigma - CODATA.Sigma))*1.0E+8, Fore => 2, Aft => 12, Exp => 0);  Put_Line ("E-8*W/(m**2*K**4)");

end Natural_Constants_Consistency;
