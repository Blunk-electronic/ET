------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                       BOARD OPERATIONS / VIAS                            --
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
--   ToDo:

with ada.containers;					use ada.containers;
with ada.containers.doubly_linked_lists;
with ada.containers.indefinite_doubly_linked_lists;

with et_board_geometry;					use et_board_geometry;
use et_board_geometry.pac_geometry_2;

with et_pcb_signal_layers;				use et_pcb_signal_layers;
with et_generic_modules;				use et_generic_modules;

with et_via_category;					use et_via_category;
with et_via;							use et_via;
with et_vias;							use et_vias;

with et_net_names;						use et_net_names;
with et_nets;							use et_nets;

with et_object_status;					use et_object_status;
with et_logging;						use et_logging;
with et_coordinates_abs_rel;			use et_coordinates_abs_rel;

with et_cmd_origin_to_commit;			use et_cmd_origin_to_commit;


package et_board_ops_vias is

	use pac_generic_modules;



	-- Returns the positions (x/y) of all vias of the given net.
	-- The list of returned points uses fixed point coordinates
	-- as the vias are placed by the operator (their positions are man-made):
	function get_via_positions (
		net_cursor : in pac_nets.cursor)
		return pac_points.list;


	-- Moves a via that is in the given catch zone.
	-- Argument coordinates determines whether to move
	-- absolute or relative as given by argument point.
	-- Only the first via that is in the given zone will
	-- be moved:
	procedure move_via (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		coordinates		: in type_coordinates; -- relative/absolute
		point			: in type_vector_model; -- x/y -- CS: rename to destination
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


	-- Copies a via that is in the given catch zone.
	-- The new via will be connected to the same net
	-- as the original via.
	-- Argument coordinates determines whether to copy to
	-- an absolute or relative position as given by argument point.
	-- Only the first via that is in the given zone will
	-- be copies:
	procedure copy_via (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		coordinates		: in type_coordinates; -- relative/absolute
		point			: in type_vector_model; -- x/y -- CS: rename to destination
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


	-- Deletes a via that is in the given catch zone.
	-- Only the first via that is in the given zone will
	-- be deleted:
	procedure delete_via (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);



	-- Sets the proposed-flag of all vias which are
	-- in the given zone around the given place
	-- Adds to count the number of vias that have been found:
	procedure propose_vias (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		count			: in out natural;
		log_threshold	: in type_log_level);


	-- Clears the status flags of all vias:
	procedure reset_status_vias (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);





-- GROUPS:

	-- Sets "selected" flag of all vias
	-- that are in the given area and in any
	-- of the given signal layers:
	procedure group_vias_in_rectangular_area (
		module_cursor	: in pac_generic_modules.cursor;
		area			: in type_area;
		layers			: in pac_signal_layers.set;
		log_threshold	: in type_log_level);



	-- Returns a list of the positions of all vias
	-- in the group:
	function get_group_via_positions (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level)
		return pac_points.list;



	-- Deletes all vias which are in the current
	-- group. This affects all vias which have the
	-- "selected"-flag set:
	-- This procedure does not do any commit operations,
	-- because this is part of a group call.
	-- It is up to the caller of this procedure to care for
	-- the commit actions:
	procedure delete_vias_in_group (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);



	-- This procedure moves selected vias by the
	-- given offset.
	-- This is a relative movement by the given offset:
	procedure move_selected_vias (
		module_cursor	: in pac_generic_modules.cursor;
		offset			: in type_vector_model; -- x/y
		log_threshold	: in type_log_level);


	-- Sets the "moving" flag of all selected vias
	-- if "invert" is false (default).
	-- Clears the "moving" flag of all selected vias
	-- if "invert" is true:
	procedure set_selected_vias_as_moving (
		module_cursor	: in pac_generic_modules.cursor;
		invert			: in boolean := false;
		log_threshold	: in type_log_level);


	-- Copies selected vias devices by the
	-- given offset:
	procedure copy_selected_vias (
		module_cursor	: in pac_generic_modules.cursor;
		offset			: in type_vector_model; -- x/y
		log_threshold	: in type_log_level);


---------------------------------------------------------------------------

	type type_object_via is record
		via_cursor	: pac_vias.cursor;
		net_cursor	: pac_nets.cursor;
	end record;


	-- Returns true if all cursors of the given
	-- via object point to no_element:
	function is_empty (
		via : in type_object_via)
		return boolean;


	function get_net_name (
		via	: in type_object_via)
		return type_net_name;



	function get_via (
		via	: in type_object_via)
		return type_via;



	package pac_objects is new doubly_linked_lists (type_object_via);


	function get_net_name (
		object : in pac_objects.cursor)
		return type_net_name;



	-- Returns the number of items stored in the given list:
	function get_count (
		objects : in pac_objects.list)
		return natural;



	-- Returns the first via according to the given flag.
	-- If no vias has been found,
	-- then the selector via_cursor in the return is no_element
	-- and the selector net_cursor is no_element:
	function get_first_object (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return type_object_via;


	-- Collects all vias
	-- according to the given flag and returns them in a list:
	function get_objects (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return pac_objects.list;



	-- Modifies the status flag of a via:
	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level);


	-- Modifies the status flag of a via indicated by a cursor:
	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		object_cursor	: in pac_objects.cursor;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level);




	-- Places a via in the given net:
	procedure place_via (
		module_cursor	: in pac_generic_modules.cursor;
		net_name		: in type_net_name; -- reset_n
		via				: in type_via;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


	-- Returns the name of the net that is connected
	-- with the given via:
	function get_net (
		module_cursor	: in pac_generic_modules.cursor;
		via				: in type_via)
		return type_net_name;


	-- Copies a via of a net by the given x/y destination
	-- or to the given x/y destination:
	procedure copy_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		coordinates		: in type_coordinates; -- relative/absolute
		destination		: in type_vector_model;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);



	-- Moves an object:
	procedure move_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		coordinates		: in type_coordinates; -- relative/absolute
		destination		: in type_vector_model; -- x/y
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


	-- Deletes an object:
	procedure delete_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


end et_board_ops_vias;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
