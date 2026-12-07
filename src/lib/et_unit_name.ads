------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                             UNIT NAME                                    --
--                                                                          --
--                              S p e c                                     --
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
-- <http://www.gnu.org/licenses/>.                                          --
------------------------------------------------------------------------------

--   For correct displaying set tab width in your editor to 4.

--   The two letters "CS" indicate a "construction site" where things are not
--   finished yet or intended for the future.

--   Please send your questions and comments to:
--
--   info@blunk-electronic.de
--   or visit <http://www.blunk-electronic.de> for more contact data
--
-- history of changes:
--
-- 
-- To Do:
--
--


with ada.strings.bounded;				use ada.strings.bounded;

with et_logging;						use et_logging;


package et_unit_name is

	unit_name_length_max : constant natural := 50;

	-- CS unit_name_characters, length check, character check
	package pac_unit_name is new generic_bounded_length (unit_name_length_max);

	type type_unit_name is new pac_unit_name.bounded_string;

	use pac_unit_name;


	function get_length (
		unit : in type_unit_name)
		return natural;


	unit_name_default : constant type_unit_name :=
		type_unit_name (pac_unit_name.to_bounded_string (""));

	-- function to_string    is new et_bounded_string_helpers.to_string   (pac_unit_name, from_type => type_unit_name);


	-- Converts the given string to a unit name. Converts to upper case.
	-- CS do character and length checks
	function to_unit_name (
		unit_name : in string)
		return type_unit_name;


	procedure reset_unit_name (
		unit_name : in out type_unit_name);


	-- Logs a message like "WARNING. Unit D not found."
	-- The severity decides whether to output the message on
	-- the console. Currently this is done only when the severity
	-- is ERROR:
	procedure message_unit_not_found (
		severity	: in type_message_severity;
		name		: in type_unit_name);


end et_unit_name;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
