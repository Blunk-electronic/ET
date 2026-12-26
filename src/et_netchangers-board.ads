------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                          NETCHANGERS / BOARD                             --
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




package et_netchangers.board is

	use et_board_geometry;
	use pac_geometry_2;


	function to_string (
		position	: in type_netchanger_position_board)
		return string;



	procedure set_place (
		netchanger	: in out type_netchanger;
		place		: in type_vector_model);


	function get_place (
		netchanger	: in type_netchanger)
		return type_vector_model;


	procedure set_place_relative (
		netchanger	: in out type_netchanger;
		offset		: in type_vector_model);


	procedure set_layer (
		netchanger	: in out type_netchanger;
		layer		: in type_signal_layer);


	function get_layer (
		netchanger	: in type_netchanger)
		return type_signal_layer;


	-- This function returns a full layer
	-- identification like L4:
	function get_layer (
		netchanger	: in type_netchanger)
		return string;



	-- Returns true if the given netchanger
	-- in the given signal layer and in the
	-- given area:
	function in_layer_and_in_area ( -- CS: rename to in_area_and_in_layer
		netchanger	: in type_netchanger;
		layer		: in type_signal_layer; -- CS: swap order of layer and area
		area		: in type_area)
		return boolean;


	-- Returns true if the given netchanger is in any
	-- of the given signal layers.
	-- (For more see function in_area_and_in_layer):
	function in_area_and_in_any_layer (
		netchanger	: in type_netchanger;
		area		: in type_area;
		layers		: in pac_signal_layers.set)
		return boolean;





-- CATCH ZONE:

	-- Returns true if the given netchanger is in
	-- the given catch zone:
	function in_catch_zone (
		netchanger	: in type_netchanger;
		zone		: in type_catch_zone)
		return boolean;




-- STATUS:


	function is_selected (
		netchanger : in type_netchanger)
		return boolean;


	function is_proposed (
		netchanger : in type_netchanger)
		return boolean;


	function is_moving (
		netchanger : in type_netchanger)
		return boolean;


	procedure set_proposed (
		netchanger : in out type_netchanger);


	-- Sets the selected flag in both schematic
	-- and board symbol:
	procedure set_selected (
		netchanger : in out type_netchanger);


	procedure set_moving (
		netchanger : in out type_netchanger);


	procedure clear_moving (
		netchanger : in out type_netchanger);


	procedure modify_status (
		netchanger	: in out type_netchanger;
		operation	: in type_status_operation);


	-- Resets the status flags in both schematic
	-- and board symbol:
	procedure reset_status (
		netchanger	: in out type_netchanger);


end et_netchangers.board;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
