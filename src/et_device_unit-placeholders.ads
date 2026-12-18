------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                       DEVICE UNIT / PLACEHOLDERS                         --
--                                                                          --
--                               S p e c                                    --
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
-- DESCRIPTION:
--
-- This package describes the placeholders of a unit.
-- It contains also associated subprograms to operate with
-- placeholders.
--
-- history of changes:
--
-- To Do:


package et_device_unit.placeholders is


	-- Returns the placeholders of the unit.
	-- If the unit is virtual, then default placeholders
	-- are returned:
	function get_placeholders (
		unit : in type_device_unit)
		return type_text_placeholders;


	-- Returns a placeholder specified by meaning:
	function get_placeholder (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return type_text_placeholder;


	-- Returns the place (x/y) of a placeholder:
	function get_placeholder_place (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return type_vector_model;


	-- Returns true if the specified placeholder
	-- is in the given catch zone:
	function placeholder_in_catch_zone (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning;
		zone	: in type_catch_zone)
		return boolean;




	-- Moves the placeholder given by meaning.
	-- If coordinates is absolute, then the placeholder
	-- is moved to the given point.
	-- If coordinates is relative, then the placeholder
	-- is moved by the x/y-distance given by point:
	procedure move_placeholder (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning;
		coordinates	: in type_coordinates; -- relative/absolute
		point		: in type_vector_model); -- x/y



	-- Rotates the placeholder given by meaning.
	-- If toggle is true, then the rotation toggles between
	-- horizonal and vertical. Otherwise, the rotation is
	-- set as given by rotation:
	procedure rotate_placeholder (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning;
		toggle		: in boolean;
		rotation	: in type_rotation_documentation);



	-- If a unit is rotated in the schematic, then according
	-- to the new rotation of the unit,
	-- the placeholders must be rotated also. This is
	-- about the rotation of the placeholders about their own origin
	-- and the rotation about the origin of the unit:
	procedure rotate_placeholders (
		unit		: in out type_device_unit;
		rotation	: in type_rotation_model);







-- STATUS:

	procedure modify_status (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning;
		operation	: in type_status_operation);


	-- Returns true if the given placeholder is proposed:
	function is_proposed (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return boolean;


	-- Returns true if the given placeholder is selected:
	function is_selected (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return boolean;



	procedure set_proposed (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning);


	-- Resets the status of all placeholders:
	procedure reset_status_placeholders (
		unit		: in out type_device_unit);


	-- Assigns the placeholders to the given unit.
	-- The unit must be real. Otherwise exception is raised:
	procedure set_placeholders (
		unit			: in out type_device_unit;
		placeholders	: in type_text_placeholders);




end et_device_unit.placeholders;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
