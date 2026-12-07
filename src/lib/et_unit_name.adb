------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                             UNIT NAME                                    --
--                                                                          --
--                              B o d y                                     --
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
--   history of changes:
--

-- with ada.text_io;			use ada.text_io;
with ada.characters.handling;	use ada.characters.handling;


package body et_unit_name is

	function get_length (
		unit : in type_unit_name)
		return natural
	is (natural (length (pac_unit_name.bounded_string (unit))));




	-- function to_string (unit_name : in type_unit_name) return string is begin
	-- 	return pac_unit_name.to_string (unit_name);
	-- end;



	function to_unit_name (
		unit_name : in string)
		return type_unit_name
	is begin
		-- CS do character and length checks
		return type_unit_name (pac_unit_name.to_bounded_string (to_upper (unit_name)));
	end to_unit_name;




	procedure reset_unit_name (
		unit_name : in out type_unit_name)
	is begin
		unit_name := unit_name_default;
	end reset_unit_name;






	procedure message_unit_not_found (
		severity	: in type_message_severity;
		name		: in type_unit_name)
	is

		function get_message_text (
			name : in type_unit_name)
			return string
		is ("Unit " & to_string (name) & " not found !");


	begin
		case severity is
			when SEVERITY_ERROR =>
				log (
					importance	=> severity,
					text		=> get_message_text (name),
					console		=> true);

			when others =>
				log (
					importance	=> severity,
					text		=> get_message_text (name),
					console		=> false);
		end case;
	end message_unit_not_found;




end et_unit_name;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
