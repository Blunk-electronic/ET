------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                       BOARD OPERATIONS / DEVICES                         --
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
with ada.containers.indefinite_doubly_linked_lists;

with et_board_coordinates;				use et_board_coordinates;
with et_board_geometry;					use et_board_geometry;
use et_board_geometry.pac_geometry_2;

with et_generic_modules;				use et_generic_modules;
with et_package_model_name;				use et_package_model_name;
with et_device_placeholders;			use et_device_placeholders;
with et_device_placeholders.packages;	use et_device_placeholders.packages;
with et_device_prefix;					use et_device_prefix;
with et_device_name;					use et_device_name;
with et_device_property_level;			use et_device_property_level;

with et_device_electrical;				use et_device_electrical;
with et_devices_electrical;				use et_devices_electrical;

with et_device_non_electrical;			use et_device_non_electrical;
with et_devices_non_electrical;			use et_devices_non_electrical;

with et_display.board;					use et_display.board;

with et_nets;							-- use et_nets;

with et_terminal;						use et_terminal;
with et_terminals;						use et_terminals;
with et_terminal_name;					use et_terminal_name;
with et_assembly_technology;			use et_assembly_technology;
with et_pcb_sides;						use et_pcb_sides;

with et_object_status;					use et_object_status;
with et_logging;						use et_logging;
with et_coordinates_abs_rel;			use et_coordinates_abs_rel;

with et_cmd_origin_to_commit;			use et_cmd_origin_to_commit;


package et_board_ops_devices is


	use pac_generic_modules;



-- ELECTRICAL DEVICES:


	type type_object_electrical is record
		cursor : pac_devices_electrical.cursor;
	end record;


	-- Returns true if the given object is empty:
	function is_empty (
		object	: in type_object_electrical)
		return boolean;



	-- Returns the device name of the given object
	-- as string in the form like "T1":
	function get_device_name (
		object	: in type_object_electrical)
		return string;


	function get_device_name (
		object	: in type_object_electrical)
		return type_device_name;



	-- Modifies that status flag of an electrical device:
	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		device			: in type_object_electrical;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level);



	-- Sets the proposed-flag of the package of
	-- all real electrical devices which are in the
	-- given zone around the given place.
	-- Adds to count the number of devices that have been found:
	procedure propose_electrical_devices (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		count			: in out natural; -- the number of affected devices
		log_threshold	: in type_log_level);






	-- Returns the first electrical device according
	-- to the given flag.
	-- If no device has been found, then a warning is output,
	-- and the return is no_element:
	function get_first_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return type_object_electrical;





	-- Moves a device in the board layout in x/y direction.
	-- Leaves rotation and face (top/bottom) as it is.
	-- Automatically detects whether the given device is
	-- electrical or non-electrical. However, the device
	-- is assumed to exist. Otherwise an exception is raised:
	procedure move_device (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- IC45
		coordinates		: in type_coordinates; -- relative/absolute
		point			: in type_vector_model; -- x/y
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


	-- Rotates a device in the board layout.
	-- Leaves x/y and face (top/bottom) as it is.
	-- Automatically detects whether the given device is
	-- electrical or non-electrical. However, the device
	-- is assumed to exist. Otherwise an exception is raised:
	procedure rotate_device (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- IC45
		coordinates		: in type_coordinates; -- relative/absolute
		rotation		: in et_board_geometry.type_rotation_model := 90.0;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);



	-- Flips a device in the board layout from top to bottom or vice versa.
	-- Leaves x/y and rotation as it is.
	-- Resets the positions of all placeholders to their default
	-- as specified in the package model.
	-- Automatically detects whether the given device is
	-- electrical or non-electrical. However, the device
	-- is assumed to exist. Otherwise an exception is raised:
	-- 1. If toggle is false, then the destination face must be
	-- provided.
	-- 2. If toggle is true, then the face of the targeted device
	--    is changed from top to bottom or vice versa.
	--    The argument face is then ignored.
	procedure flip_device (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- IC45
		toggle			: in boolean := false;
		face			: in type_face := TOP; -- top/bottom
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);




--------------------------------------------------------------------------

-- NON-ELECTRICAL DEVICES:


	-- Returns true if the device exists in the given module:
	function non_electrical_device_exists (
		module	: in pac_generic_modules.cursor;
		device	: in type_device_name)
		return boolean;





	-- Returns the cursor to the given non-electrical device
	-- in the given module.
	-- If the device does not exist, then no_element is returned:
	function get_non_electrical_device (
		module	: in pac_generic_modules.cursor;
		device	: in type_device_name) -- FD1
		return pac_devices_non_electrical.cursor;






-- SHOW DEVICE:

	-- Sets the given non-electrical device as selected.
	-- Assumes that the given device exists. Otherwise
	-- an exception is raised:
	procedure show_non_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- FD1, MH2
		log_threshold	: in type_log_level);


	-- Returns properties of the given non-electrical device.
	-- 1. The given device must exist. Otherwise an exception
	--    will be raised.
	-- 2. Level determines the degree and amount of information to be returned.
	-- 3. By default no linebreaks are inserted in the output,
	--    so that the result is a single line.
	-- 4. If linebreaks is true, then linebreaks are inserted.
	--    This is useful when the output is to be displayed
	--    in a window or if it is to be written in a file:
	function get_device_properties (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name;
		level			: in type_properties_level;
		linebreaks		: in boolean := false;
		log_threshold	: in type_log_level)
		return string;





	type type_object_non_electrical is record
		cursor : pac_devices_non_electrical.cursor;
	end record;


	-- Returns true if the given object is empty:
	function is_empty (
		object	: in type_object_non_electrical)
		return boolean;



	-- Returns the device name of the given object
	-- as string in the form like "FD1":
	function get_device_name (
		object	: in type_object_non_electrical)
		return string;


	function get_device_name (
		object	: in type_object_non_electrical)
		return type_device_name;



	-- Modifies that status flag of a non-electrical device:
	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		device			: in type_object_non_electrical;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level);


	-- Sets the proposed-flag of all real non-electrical
	-- devices which are in the
	-- given zone around the given place.
	-- Adds to count the number of devices that have been found:
	procedure propose_non_electrical_devices (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		count			: in out natural; -- the number of affected devices
		log_threshold	: in type_log_level);


	-- Clears the status flags all non-electrical devices:
	procedure reset_status_non_electrical_devices (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);


	-- Returns the first non-electrical device according to the given flag.
	-- If no device has been found, then a warning is output,
	-- and the return is no_element:
	function get_first_non_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return pac_devices_non_electrical.cursor;
	-- CS: return a type_object_non_electrical similar as
	-- with procedure get_first_electrical_device ?


	-- Returns the first device according to the given flag.
	-- If no device has been found,
	-- then the return is no_element:
	function get_first_non_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return type_object_non_electrical;




-- DEVICE ADD and COPY:


	-- Returns all non-electrical devices that have the given prefix:
	function get_non_electrical_devices_by_prefix (
		module_cursor	: in pac_generic_modules.cursor;
		prefix			: in type_device_prefix; -- FD
		log_threshold	: in type_log_level)
		return pac_devices_non_electrical.map;



	-- Adds a non-electrical device to the board:
	procedure add_non_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		package_model	: in type_package_model_name; -- ../lbr/packages/fiducial.pac
		position		: in type_board_object; -- x,y,rotation,face
		prefix			: in type_device_prefix; -- FD
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);

	-- CS procedure add_device with explicit device name like MH1



	-- Copies a non-electrical device to the given destination.
	-- Assumes that the specified device exists. Otherwise
	-- an exception is raised:
	procedure copy_non_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- FD1
		destination		: in type_vector_model; -- x,y
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


	-- Copies a non-electrical device by given offset.
	-- Assumes that the specified device exists. Otherwise
	-- an exception is raised:
	procedure copy_non_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		device_cursor	: in pac_devices_non_electrical.cursor;
		offset			: in type_vector_model; -- x,y
		log_threshold	: in type_log_level);




	-- Deletes a non-electrical device in the board layout.
	-- Assumes that the specified device exists. Otherwise
	-- an exception will be raised.
	-- NOTE: Electrical devices must be deleted in the schematic domain !
	procedure delete_non_electrical_device (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- FD1 -- CS cursor insted ?
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);


	-- Renames a non-electrical device in the board layout.
	-- Assumes that the device named after device_name_before
	-- exists. Otherwise an exception will be raised:
	procedure rename_non_electrical_device (
		module_cursor		: in pac_generic_modules.cursor;
		device_name_before	: in type_device_name; -- FD1
		device_name_after	: in type_device_name; -- FD3
		commit_design		: in type_commit_design := DO_COMMIT;
		log_threshold		: in type_log_level);





-- GROUPS:

	-- Sets "selected" flag of all devices (electrical and
	-- non-electrical) that are in the given area and on
	-- the given face of the board:
	procedure group_devices_in_rectangular_area (
		module_cursor	: in pac_generic_modules.cursor;
		area			: in type_area;
		face			: in type_face;
		log_threshold	: in type_log_level);


	-- Returns a list of the positions of all devices
	-- in the group:
	function get_group_device_positions (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level)
		return pac_points.list;


	-- Deletes all non-electrical devices which are in the current
	-- group. This affects all devices which have the
	-- "selected"-flag set:
	-- This procedure does not do any commit operations,
	-- because this is part of a group call.
	-- It is up to the caller of this procedure to care for
	-- the commit actions:
	procedure delete_non_electrical_devices_in_group (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);


	-- This procedure moves selected devices by the
	-- given offset.
	-- This is a relative movement by the given offset:
	procedure move_selected_devices (
		module_cursor	: in pac_generic_modules.cursor;
		offset			: in type_vector_model; -- x/y
		log_threshold	: in type_log_level);


	-- Sets the "moving" flag of all selected devices:
	procedure set_selected_devices_as_moving (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);

	-- CS: Merge this procedure with procedure
	-- set_selected_devices_as_moving and add a
	-- parameter that indicates whether is is a
	-- "set moving" or "set not moving" action.
	-- CS: See procedure set_selected_conductors_as_moving in
	-- et_board_ops_conductors for example.
	procedure set_selected_devices_as_not_moving (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);


	-- Copies selected non-electrical devices by the
	-- given offset:
	procedure copy_selected_non_electrical_devices (
		module_cursor	: in pac_generic_modules.cursor;
		offset			: in type_vector_model; -- x/y
		log_threshold	: in type_log_level);







-- PLACEHOLDERS:

	-- Resets the positions of placeholders back to the
	-- defaults as specified in the package model:
	procedure reset_placeholder_positions (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- IC45
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);



	-- Moves the placeholder given by meaning, layer, face and index.
	-- Automatically detects whether the given device is
	-- electrical or non-electrical.
	-- It assumes that the given device exists. Otherwise an
	-- exception is raised.
	-- NOTE: Index identifies the targeted placeholder in connection
	--       with its meaning. For example, if meaning is "value" and index is 3
	--       then the 3rd value placeholder is adressed.
	--
	-- If no matching placeholder has been found, then nothing happens.
	-- CS: A log message should be output.
	-- CS; An error flag output by this procedure could be useful.
	--
	-- If coordinates is absolute, then the affected placeholder
	-- is moved to the given point and its anchor mode set accordingly.
	-- If coordinates is relative, then the affected placeholder
	-- is moved by the x/y-distance given by point and its anchor mode
	-- set accordingly:
	procedure move_placeholder (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- IC45
		meaning			: in type_placeholder_meaning; -- name, value, purpose
		layer			: in type_placeholder_layer; -- silkscreen, assy doc
		face			: in type_face; -- top/bottom
		index			: in type_placeholder_index; -- 1, 2, 3, ...
		coordinates		: in type_coordinates; -- relative/absolute
		point			: in type_vector_model; -- x/y
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);



	-- Rotates the placeholder given by meaning, layer, face and index.
	-- about its origin.
	-- Automatically detects whether the given device is
	-- electrical or non-electrical.
	-- It assumes that the given device exists. Otherwise an
	-- exception is raised.
	-- Rotates the placeholder given by meaning, layer, face and index.
	-- NOTE: Index identifies the targeted placeholder in connection
	--       with its meaning. For example, if meaning is "value" and index is 3
	--       then the 3rd value placeholder is adressed.
	--
	-- If no matching placeholder has been found, then nothing happens.
	-- CS: A log message should be output.
	-- CS; An error flag output by this procedure could be useful.
	--
	-- If coordinates is absolute, then the placeholder
	-- is rotated to the given rotation.
	-- If coordinates is relative, then the placeholder
	-- is rotated by the given rotation:
	procedure rotate_placeholder (
		module_cursor	: in pac_generic_modules.cursor;
		device_name		: in type_device_name; -- IC45
		meaning			: in type_placeholder_meaning; -- name, value, purpose
		layer			: in type_placeholder_layer; -- silkscreen, assy_doc
		face			: in type_face; -- top/bottom
		index			: in type_placeholder_index; -- 1, 2, 3, ...
		coordinates		: in type_coordinates;
		rotation		: in type_rotation_model := 90.0;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level);



	type type_object_placeholder is record -- CS discriminant ?
		device_electrical		: pac_devices_electrical.cursor;
		device_non_electrical	: pac_devices_non_electrical.cursor;
		-- device		: pac_devices_non_electrical.cursor;
		placeholder	: pac_text_placeholders.cursor;
		layer		: type_placeholder_layer;
		face		: type_face;
		index		: type_placeholder_index;
	end record;



	function get_device_name (
		placeholder	: in type_object_placeholder)
		return type_device_name;


	function get_device_name (
		placeholder	: in type_object_placeholder)
		return string;


	function get_place (
		placeholder	: in type_object_placeholder)
		return type_vector_model;


	function get_layer (
		placeholder	: in type_object_placeholder)
		return string;


	function get_meaning (
		placeholder	: in type_object_placeholder)
		return type_placeholder_meaning;


	function to_string (
		placeholder	: in type_object_placeholder)
		return string;



	-- Sets the proposed-flag of all placeholders which are in the
	-- given zone around the given place.
	-- Adds to count the number of placeholders that have been found:
	procedure propose_placeholders (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		layers			: in type_layer_display_status;
		count			: in out natural; -- the number of affected placeholders
		log_threshold	: in type_log_level);




	-- Modifies the status flag of a placeholder:
	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		placeholder		: in type_object_placeholder;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level);




	-- Returns the first placeholder according to the given flag.
	-- If no placeholder has been found, then the return is no_element:
	function get_first_placeholder (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return type_object_placeholder;



	-- Resets the status flags of all placeholders of all devices:
	procedure reset_status_placeholders (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);



------------------------------------------------------------------------


-- OBJECTS:

	type type_object_category is (
		CAT_VOID,
		CAT_ELECTRICAL_DEVICE,
		CAT_NON_ELECTRICAL_DEVICE,
		CAT_PLACEHOLDER
		);


	-- This type wraps all kinds of devices into a single type:
	type type_object (cat : type_object_category) is record
		case cat is
			when CAT_VOID => null;

			when CAT_ELECTRICAL_DEVICE =>
				electrical_device		: type_object_electrical;

			when CAT_NON_ELECTRICAL_DEVICE =>
				non_electrical_device	: type_object_non_electrical;

			when CAT_PLACEHOLDER =>
				placeholder : type_object_placeholder;
		end case;
	end record;


	package pac_objects is new indefinite_doubly_linked_lists (type_object);



	-- Returns the number of items stored in the given list:
	function get_count (
		objects : in pac_objects.list)
		return natural;



	-- Returns the first object (electrical, non-electrical device, placeholder)
	-- according to the given flag.
	-- If nothing found, then the return is a void object (CAT_VOID):
	function get_first_object (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return type_object;


	-- Collects all objects (electrical, non-electrical devices, placeholders)
	-- according to the given flag and returns them in a list:
	function get_objects (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return pac_objects.list;



	-- Modifies the status flag of an object:
	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level);



	-- Modifies the status flag of an object indicated by a cursor:
	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		object_cursor	: in pac_objects.cursor;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level);


	-- Resets the status flags of
	-- all electrical and non-electrical devices:
	procedure reset_status_objects (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level);




-- COPY:

	procedure copy_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		destination		: in type_vector_model;
		log_threshold	: in type_log_level);



-- MOVE, DELETE, FLIP:

	procedure move_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		destination		: in type_vector_model;
		log_threshold	: in type_log_level);


	procedure rotate_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		log_threshold	: in type_log_level);



	procedure delete_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		log_threshold	: in type_log_level);


	procedure flip_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		log_threshold	: in type_log_level);



-- RENAME:

	procedure rename_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		new_name_device	: in type_device_name;
		-- CS add argument for new names of other kinds of objects
		log_threshold	: in type_log_level);



-- SHOW:

	procedure show_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object;
		log_threshold	: in type_log_level);





-- TERMINALS:

	-- Returns the positions (x/y) of the terminals of
	-- devices, netchangers and submodules of the given net.
	-- The default assembly variant is assumed (means all devices are mounted).
	-- If the argument "observe_techno" is true, then the technology (SMT, THT)
	-- given in argument "technology" is used to filter out terminals:
	-- If "observe_techno" is false (default) then all terminals are processed
	-- and "technology" has no meaning (don't care):
	function get_terminal_positions (
		module_cursor	: in pac_generic_modules.cursor;
		net_cursor		: in et_nets.pac_nets.cursor;
		observe_techno	: in boolean := false;
		technology		: in type_assembly_technology := assembly_technology_default;
		log_threshold	: in type_log_level)
		return pac_geometry_brd.pac_vectors.list;





	-- Returns the position of a terminal of the given device in the board.
	-- The device must be real (appearance SCH_PCB).
	function get_terminal_position (
		module_cursor	: in pac_generic_modules.cursor;
		device_cursor	: in pac_devices_electrical.cursor; -- IC45
		terminal_name	: in type_terminal_name) -- H7, 14
		return type_terminal_position_fine;


	-- CS ?
	-- Same as above function but takes a terminal cursor instead of a terminal name
	--function get_terminal_position (
		--module_cursor	: in pac_generic_modules.cursor;
		--device_cursor	: in et_schematic.pac_devices_electrical.cursor; -- IC45
		--terminal_cursor	: in pac_terminals.cursor) -- H7, 14
		--return type_terminal_position_fine;



	-- Returns the unconnected terminals of the given device
	-- in the given module. This query assumes the default assembly
	-- variant, means the device of interest exists in any case.
	-- If the given device is virtual (like a GND),
	-- then an empty list will be returned:
	function get_unconnected_terminals (
		module_cursor	: in pac_generic_modules.cursor;
		device_cursor	: in pac_devices_electrical.cursor; -- IC45
		log_threshold	: in type_log_level)
		return pac_terminals.map;




end et_board_ops_devices;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
