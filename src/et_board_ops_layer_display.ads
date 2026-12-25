------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                    BOARD OPERATIONS / LAYER DISPLAY                      --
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
-- DESCRIPTION:
--
-- This package is about displaying and hiding layers
-- of objects, conductors, restrict objects.
--
--
--  To Do:
--
--


with et_pcb_sides;					use et_pcb_sides;
with et_pcb_signal_layers;			use et_pcb_signal_layers;

with et_module_names;				use et_module_names;
with et_generic_modules;			use et_generic_modules;

with et_display;					use et_display;
with et_display.board;				use et_display.board;

with et_logging;					use et_logging;

with et_cmd_origin_to_commit;		use et_cmd_origin_to_commit;



package et_board_ops_layer_display is

	use pac_generic_modules;


	-- Fetches the information about displayed or hidden layers
	-- and outputs it via variable "layers":
	procedure set_layers_status (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: out type_layer_display_status);


	procedure display_outline (
		module_cursor	: in pac_generic_modules.cursor;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_ratsnest (
		module_cursor	: in pac_generic_modules.cursor;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_silkscreen (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_assy_doc (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_keepout (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_stencil (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_stopmask (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_origins (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


	procedure display_vias (
		module_cursor	: in pac_generic_modules.cursor;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);




-- CONDUCTORS:

	procedure display_conductor (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: in pac_signal_layers.set;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);

	function get_displayed_conductors (
		module_cursor	: in pac_generic_modules.cursor)
		return pac_signal_layers.set;




-- ROUTE RESTRICT:

	procedure display_route_restrict (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: in pac_signal_layers.set;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);


-- VIA RESTRICT:

	procedure display_via_restrict (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: in pac_signal_layers.set;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level);

end et_board_ops_layer_display;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
