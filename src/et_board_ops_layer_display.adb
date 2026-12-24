------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                    BOARD OPERATIONS / LAYER DISPLAY                      --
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

--   For correct displaying set tab with in your editor to 4.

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


-- with ada.exceptions;				use ada.exceptions;


-- with ada.text_io;			use ada.text_io;
with ada.strings;					use ada.strings;

with et_module;						use et_module;
-- with et_modes.board;
-- with et_undo_redo;
-- with et_commit;



package body et_board_ops_layer_display is


	procedure set_layers_status (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: out type_displayed_layers)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in type_generic_module)
		is begin
			layers := module.board.displayed_layers;
		end query_module;


	begin
		query_element (module_cursor, query_module'access);
	end set_layers_status;






	procedure display_outline (
		module_cursor	: in pac_generic_modules.cursor;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_outline (module.board.displayed_layers, status);
		end query_module;

	begin

		log (text => "module " & to_string (module_cursor)
			& " display board outline " & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_outline;





	procedure display_ratsnest (
		module_cursor	: in pac_generic_modules.cursor;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_ratsnest (module.board.displayed_layers, status);
		end query_module;

	begin

		log (text => "module " & to_string (module_cursor)
			& " display ratsnest/airwires " & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_ratsnest;





	procedure display_silkscreen (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_silkscreen (module.board.displayed_layers, face, status);
		end query_module;

	begin

		log (text => "module " & to_string (module_cursor)
			& " display silkscreen "
			& to_string (face) & space & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_silkscreen;






	procedure display_assy_doc (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_assy_doc (module.board.displayed_layers, face, status);
		end query_module;

	begin

		log (text => "module " & to_string (module_cursor)
			& " display assembly documenation "
			& to_string (face) & space & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_assy_doc;





	procedure display_keepout (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_keepout (module.board.displayed_layers, face, status);
		end query_module;

	begin

		log (text => "module " & to_string (module_cursor)
			& " display keepout "
			& to_string (face) & space & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_keepout;





	procedure display_stencil (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_stencil (module.board.displayed_layers, face, status);
		end query_module;

	begin
		log (text => "module " & to_string (module_cursor)
			& " display stencil "
			& to_string (face) & space & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_stencil;






	procedure display_stopmask (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_stopmask (module.board.displayed_layers, face, status);
		end query_module;

	begin

		log (text => "module " & to_string (module_cursor)
			& " display stopmask "
			& to_string (face) & space & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_stopmask;







	procedure display_origins (
		module_cursor	: in pac_generic_modules.cursor;
		face			: in type_face;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_device_origins (module.board.displayed_layers, face, status);
		end query_module;

	begin

		log (text => "module " & to_string (module_cursor)
			& " display origins "
			& to_string (face) & space & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_origins;





	procedure display_vias (
		module_cursor	: in pac_generic_modules.cursor;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
		begin
			display_vias (module.board.displayed_layers, status);
		end query_module;

	begin
		log (text => "module " & to_string (module_cursor)
			& " display vias " & to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_vias;





	procedure display_conductor (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: in pac_signal_layers.set;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		-- Iterates through the given layer set
		-- and enables them one by one:
		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);


			procedure query_layer (
				c : in pac_signal_layers.cursor)
			is
				use pac_signal_layers;
				ly : type_signal_layer renames element (c);
			begin
				log (text => "layer " & to_string (ly),
					 level => log_threshold + 1);

				module.board.displayed_layers.conductors (ly) := status;
			end query_layer;

		begin
			layers.iterate (query_layer'access);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			 & " display signal layers " & to_string (layers)
			 & " status " & to_string (status),
			level => log_threshold);

		log_indentation_up;

		update_element (
			container	=> generic_modules,
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_conductor;






	procedure display_route_restrict (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: in pac_signal_layers.set;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);


			procedure query_layer (
				c : in pac_signal_layers.cursor)
			is
				use pac_signal_layers;
				ly : type_signal_layer renames element (c);
			begin
				log (text => "layer " & to_string (ly),
					 level => log_threshold + 1);

				module.board.displayed_layers.route_restrict (ly) := status;
			end query_layer;

		begin
			layers.iterate (query_layer'access);

			--display_route_restrict (module.board.displayed_layers, layers, status);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " display route restrict layer(s) "
			& to_string (layers) & space
			& to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_route_restrict;







	procedure display_via_restrict (
		module_cursor	: in pac_generic_modules.cursor;
		layers			: in pac_signal_layers.set;
		status			: in type_layer_status := ON;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);


			procedure query_layer (
				c : in pac_signal_layers.cursor)
			is
				use pac_signal_layers;
				ly : type_signal_layer renames element (c);
			begin
				log (text => "layer " & to_string (ly),
					 level => log_threshold + 1);

				module.board.displayed_layers.via_restrict (ly) := status;
			end query_layer;

		begin
			layers.iterate (query_layer'access);

			-- display_via_restrict (module.board.displayed_layers, layers, status);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " display via restrict layer(s) "
			& to_string (layers) & space
			& to_string (status),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end display_via_restrict;




end et_board_ops_layer_display;

-- Soli Deo Gloria


-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
