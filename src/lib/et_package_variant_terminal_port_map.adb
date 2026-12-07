------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                    PACKAGE VARIANT / TERMINAL-PORT-MAP                   --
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
-- history of changes:
--
-- To Do:
--
--


-- with ada.text_io;			use ada.text_io;
package body et_package_variant_terminal_port_map is



	procedure add_port (
		map				: in out pac_terminal_port_map.map;
		terminal_name	: in type_terminal_name;
		port_name		: in type_port_name;
		unit_name		: in type_unit_name;
		error			: out boolean)
	is
		port : type_port_in_terminal_port_map;

		inserted : boolean;
		position : pac_terminal_port_map.cursor;
	begin
		-- Assemble the port:
		port := (port_name, unit_name);

		-- Insert the port in the given terminal-port-map:
		map.insert (
			key			=> terminal_name, -- name like H4, 14, 1
			inserted	=> inserted,
			position	=> position,
			new_item	=> port);

		-- If the port has not been inserted, then
		-- set the error flag:
		error := not inserted;
	end add_port;


end et_package_variant_terminal_port_map;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
