------------------------------------------------------------------------------
-- Checked and Unchecked Computation with SI Units
-- Copyright (C) 2006, 2018, 2020, 2025, 2026 Christoph Karl Walter Grein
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
--   christ-Usch.grein@t-online.de
------------------------------------------------------------------------------

with Generic_SI;
with Elementary_Functions, Actual_Dimensions;

-- This is GNAT specific:
pragma Warnings (Off, Reason => "in instantiation at generic_si.adb:273 [-gnatwp]; "             &
                                "cannot inline ""*"" (nested package instantiation) [-gnatwp]. " &
                                "Same for generic_si.adb:287 cannot inline ""/"".");
package SI is new Generic_SI (Float, Elementary_Functions, Actual_Dimensions);

--====================================================================
-- Author    Christoph Grein
-- Version   4.1
-- Date      25 November 2026
--====================================================================
--
--====================================================================
-- History
-- Author Version   Date    Reason for change
--  C.G.    1.0  22.02.2006
--  C.G.    2.0  05.08.2018 Unit strings
--  C.G.    3.0  11.05.2020 Dimensions generic parameter
--  C.G.    4.0  23.10.2025 Elementary_Functions generic parameter
--  C.G.    4.1  25.11.2026 pragma Warnings
--====================================================================
