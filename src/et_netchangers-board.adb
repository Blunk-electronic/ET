------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                         NETCHANGERS / BOARD                              --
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


-- with ada.strings.fixed;				use ada.strings.fixed;
-- with ada.strings.bounded;		use ada.strings.bounded;
-- with ada.strings.maps;				use ada.strings.maps;




-- with ada.text_io;			use ada.text_io;
package body et_netchangers.board is


	function to_string (
		position	: in type_netchanger_position_board)
		return string
	is (to_string (position.place)
			& " layer " & to_string (position.layer));



	procedure set_place (
		netchanger	: in out type_netchanger;
		place		: in type_vector_model)
	is begin
		netchanger.position_brd.place := place;
	end set_place;




	function get_place (
		netchanger	: in type_netchanger)
		return type_vector_model
	is (netchanger.position_brd.place);





	procedure set_place_relative (
		netchanger	: in out type_netchanger;
		offset		: in type_vector_model)
	is
		place : type_vector_model;
	begin
		place := get_place (netchanger);
		move_by (place, offset);
		set_place (netchanger, place);
	end set_place_relative;






	procedure set_layer (
		netchanger	: in out type_netchanger;
		layer		: in type_signal_layer)
	is begin
		netchanger.position_brd.layer := layer;
	end set_layer;



	function get_layer (
		netchanger	: in type_netchanger)
		return type_signal_layer
	is (netchanger.position_brd.layer);



	function get_layer (
		netchanger	: in type_netchanger)
		return string
	is ("L" & to_string (get_layer (netchanger)));




	function in_layer_and_in_area (
		netchanger	: in type_netchanger;
		layer		: in type_signal_layer;
		area		: in type_area)
		return boolean
	is
		result : boolean := false;
	begin
		if get_layer (netchanger) = layer and then
		in_area (get_place (netchanger), area) then
			result := true;
		end if;

		return result;
	end in_layer_and_in_area;





	function in_area_and_in_any_layer (
		netchanger	: in type_netchanger;
		area		: in type_area;
		layers		: in pac_signal_layers.set)
		return boolean
	is
		result : boolean := false;

		use pac_signal_layers;
		layer_cursor : pac_signal_layers.cursor := layers.first;

		procedure query_layer (
			layer : type_signal_layer)
		is begin
			result := in_layer_and_in_area (
				netchanger, layer, area);
		end query_layer;

	begin
		-- Iterate through the given layer set
		-- and test if the given netchanger is in the
		-- given area and in the candidate signal layer.
		-- On match, abort the loop and return true:
		while has_element (layer_cursor) loop
			query_element (layer_cursor, query_layer'access);

			if result = true then
				exit;
			end if;

			next (layer_cursor);
		end loop;

		return result;
	end in_area_and_in_any_layer;






-- CATCH ZONE:

	function in_catch_zone (
		netchanger	: in type_netchanger;
		zone		: in type_catch_zone)
		return boolean
	is
		result : boolean := false;

		netchanger_position : constant type_vector_model :=
			netchanger.position_brd.place;

	begin
		if in_catch_zone (zone, netchanger_position) then
			result := true;
		else
			result := false;
		end if;

		return result;
	end in_catch_zone;






-- STATUS:



	function is_selected (
		netchanger : in type_netchanger)
		return boolean
	is (is_selected (netchanger.status_brd));



	function is_proposed (
		netchanger : in type_netchanger)
		return boolean
	is (is_proposed (netchanger.status_brd));



	function is_moving (
		netchanger : in type_netchanger)
		return boolean
	is (is_moving (netchanger.status_brd));



	procedure set_proposed (
		netchanger : in out type_netchanger)
	is begin
		set_proposed (netchanger.status_brd);
	end set_proposed;



	procedure set_selected (
		netchanger : in out type_netchanger)
	is begin
		set_selected (netchanger.status_sch);
		set_selected (netchanger.status_brd);
	end set_selected;


	procedure set_moving (
		netchanger : in out type_netchanger)
	is begin
		set_moving (netchanger.status_brd);
	end set_moving;


	procedure clear_moving (
		netchanger : in out type_netchanger)
	is begin
		clear_moving (netchanger.status_brd);
	end clear_moving;


	procedure modify_status (
		netchanger	: in out type_netchanger;
		operation	: in type_status_operation)
	is begin
		modify_status (netchanger.status_brd, operation);
	end modify_status;



	procedure reset_status (
		netchanger	: in out type_netchanger)
	is begin
		reset_status (netchanger.status_sch);
		reset_status (netchanger.status_brd);
	end reset_status;



end et_netchangers.board;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
