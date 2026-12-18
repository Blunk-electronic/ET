------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                              MIRRORING                                   --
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
--   history of changes:
--
-- To Do:
--
--



package et_mirroring is

	mirror_prefix : constant string := ("MIRROR_");



	-- Objects can be placed mirrored along the x or y axis or not at all.
	type type_mirror is (
		MIRROR_NO, -- CS: rename to NO_MIRROR ?
		MIRROR_ALONG_Y_AXIS,
		MIRROR_ALONG_X_AXIS);
	-- CAUTION: Package et_text derives a subtype from type_mirror !


	-- Returns an image of type_mirror and strips
	-- the prefix "MIRROR_" :
	function to_string (
		mirror	: in type_mirror)
		return string;


	-- returns the given mirror style as string
	function to_string (
		mirror	: in type_mirror;
		verbose	: in boolean)
		return string;


	-- Converts a string like "no", "along_x_axis" or
	-- "along_y_axis" to a type_mirror by prepending
	-- the prefix "MIRROR_" to the given string first:
	function to_mirror_style (
		style : in string)
		return type_mirror;



	-- Toggles the mirror status along the y-axis:
	procedure toggle_along_y (
		status : in out type_mirror);


	-- Toggles the mirror status along the x-axis:
	procedure toggle_along_x (
		status : in out type_mirror);


end et_mirroring;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
