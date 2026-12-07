------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                             DEVICE UNIT                                  --
--                                                                          --
--                               B o d y                                    --
--                                                                          --
-- Copyright (C) 2017 - 2026                                                --
-- Mario Blunk / Blunk electronic                                           --
-- Buchfinkenweg 3 / 99097 Erfurt / Germany                                 --
--                                                                          --
-- This library is free software;  you can redistribute it and/or modify it --
-- under terms of the  GNU General Public License  as published by the Free --
-- Software  Foundation;  either version 3,  or (at your  option) any later --
-- version. This library is distributed in the hope that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
--                                                                          --
-- You should have received a copy of the GNU General Public License and    --
-- a copy of the GCC Runtime Library Exception along with this program;     --
-- see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see    --
-- <http://www.gnu.org/licenses/>.
------------------------------------------------------------------------------

--   For correct displaying set tab width in your editor to 4.

--   The two letters "CS" indicate a "construction site" where things are not
--   finished yet or intended for the future.

--   Please send your questions and comments to:
--
--   info@blunk-electronic.de
--   or visit <http://www.blunk-electronic.de> for more contact data
--
--   history of changes:
--

-- with ada.text_io;			use ada.text_io;
with et_exceptions;						use et_exceptions;


package body et_device_unit is



	function is_real (
		unit : in type_device_unit)
		return boolean
	is (unit.appearance = APPEARANCE_PCB);



	function to_unit (
		appearance		: in type_appearance_schematic;
		object			: in type_schematic_object'class;
		mirror			: in type_mirror := MIRROR_NO;
		placeholders	: in type_text_placeholders := default_text_placeholders)
		return type_device_unit
	is
		unit : type_device_unit (appearance => appearance);
	begin
		case unit.appearance is
			when APPEARANCE_VIRTUAL =>
				unit := (type_schematic_object (object)
					with APPEARANCE_VIRTUAL, mirror);

			when APPEARANCE_PCB =>
				unit := (type_schematic_object (object)
					with APPEARANCE_PCB, mirror, placeholders);

		end case;

		return unit;
	end to_unit;




	function get_position (
		unit	: in type_device_unit)
		return type_schematic_object
	is (type_schematic_object (unit));






-- MIRROR STATUS:

	function get_mirror_status (
		unit	: in type_device_unit)
		return type_mirror
	is (unit.mirror_status);


	function get_mirror_status (
		unit	: in type_device_unit)
		return string
	is (to_string (unit.mirror_status));


	procedure set_mirror_status (
		unit	: in out type_device_unit;
		mirror	: in type_mirror)
	is begin
		unit.mirror_status := mirror;
	end set_mirror_status;



	procedure toggle_mirror_status (
		unit	: in out type_device_unit)
	is begin
		toggle_along_y (unit.mirror_status);
	end toggle_mirror_status;







	procedure unit_not_found (
		name : in type_unit_name)
	is begin
		raise semantic_error_1 with
			"ERROR: Unit " & to_string (name) & " not found !";
	end unit_not_found;



end et_device_unit;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
