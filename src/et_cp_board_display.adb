------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                COMMAND PROCESSOR / BOARD / LAYER DISPLAY                 --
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
-- - Make package et_board_ops_display and move stuff there.
--
--

-- with ada.text_io;			use ada.text_io;
with et_string_processing;		use et_string_processing;
with ada.characters.handling;			use ada.characters.handling;
with ada.strings;						use ada.strings;

with et_pcb_sides;						use et_pcb_sides;
with et_pcb_signal_layers;
with et_board_ops_signal_layers;
with et_board_ops_layer_display;		use et_board_ops_layer_display;
with et_display;						use et_display;
with et_display.board;					use et_display.board;

with et_modes.board;					use et_modes.board;

with et_keywords;


package body et_cp_board_display is



	procedure display_outline (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level)
	is

		-- Contains the number of fields given by the caller of this procedure:
		cmd_field_count : constant type_field_count := get_field_count (cmd);


		procedure display (
			status	: in string := "")
		is
			ls : type_layer_status;
		begin
			-- Convert the given status to type_layer_status.
			-- If no status given, assume status ON:
			if status = "" then
				ls := ON;
			else
				ls := to_layer_status (status);
			end if;

			log (text => "display outline" & space & to_string (ls),
				level => log_threshold + 1);

			log_indentation_up;

			display_outline (module, ls, log_threshold + 2);

			log_indentation_down;

			-- CS exception handler if status is invalid
		end display;


	begin
		log (text => "display board outline", level => log_threshold);
		log_indentation_up;

		case cmd_field_count is
			when 4 => display; -- if status is omitted

			when 5 => display (get_field (cmd, 5));

			when 6 .. type_field_count'last =>
				command_too_long (cmd, cmd_field_count - 1);

			when others => command_incomplete (cmd);
		end case;

		log_indentation_down;
	end display_outline;







	procedure display_ratsnest (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level)
	is

		-- Contains the number of fields given by the caller of this procedure:
		cmd_field_count : constant type_field_count := get_field_count (cmd);


		procedure display (
			status	: in string := "")
		is
			ls : type_layer_status;
		begin
			-- Convert the given status to type_layer_status.
			-- If no status given, assume status ON:
			if status = "" then
				ls := ON;
			else
				ls := to_layer_status (status);
			end if;

			log (text => "display ratsnest" & space & to_string (ls),
				level => log_threshold + 1);

			log_indentation_up;

			display_ratsnest (module, ls, log_threshold + 2);

			log_indentation_down;

			-- CS exception handler if status is invalid
		end display;


	begin
		log (text => "display ratsnest/airwires", level => log_threshold);
		log_indentation_up;

		case cmd_field_count is
			when 4 => display; -- if status is omitted

			when 5 => display (get_field (cmd, 5));

			when 6 .. type_field_count'last =>
				command_too_long (cmd, cmd_field_count - 1);

			when others => command_incomplete (cmd);
		end case;

		log_indentation_down;
	end display_ratsnest;









	procedure display_non_conductor (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level)
	is
		-- Contains the number of fields given by the caller of this procedure:
		cmd_field_count : constant type_field_count := get_field_count (cmd);


		procedure display (
			layer	: in type_noun;
			face	: in string; -- top/bottom
			status	: in string := "")
		is
			ls : type_layer_status;
			fc : type_face;
		begin
			-- Convert the given status to type_layer_status.
			-- If no status given, assume status ON:
			if status = "" then
				ls := ON;
			else
				ls := to_layer_status (status);
			end if;

			-- Convert the given face to type_face:
			fc := to_face (face);

			log (text => "display " & to_lower (to_string (layer))
				& space & to_string (ls),
				level => log_threshold + 1);

			log_indentation_up;

			case layer is
				when NOUN_SILKSCREEN =>
					display_silkscreen (module, fc, ls, log_threshold + 2);

				when NOUN_ASSY =>
					display_assy_doc (module, fc, ls, log_threshold + 2);

				when NOUN_KEEPOUT =>
					display_keepout (module, fc, ls, log_threshold + 2);

				when NOUN_STENCIL =>
					display_stencil (module, fc, ls, log_threshold + 2);

				when NOUN_STOPMASK =>
					display_stopmask (module, fc, ls, log_threshold + 2);

				when NOUN_ORIGINS =>
					display_origins (module, fc, ls, log_threshold + 2);

				when others =>
					log (SEVERITY_ERROR, "Invalid layer !");
			end case;

			log_indentation_down;

			-- CS exception handler if status is invalid
		end display;


	begin
		log (text => "display non-conductor", level => log_threshold);
		log_indentation_up;

		case cmd_field_count is
			when 5 => display (noun, get_field (cmd, 5)); -- if status is omitted

			when 6 => display (noun, get_field (cmd, 5), get_field (cmd, 6));

			when 7 .. type_field_count'last =>
				command_too_long (cmd, cmd_field_count - 1);

			when others => command_incomplete (cmd);
		end case;

		log_indentation_down;
	end display_non_conductor;








	procedure display_conductor (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level)
	is
		use et_pcb_signal_layers;

		-- Contains the number of fields given by the caller of this procedure:
		cmd_field_count : constant type_field_count := get_field_count (cmd);


		procedure display (
			layers_string	: in string;
			status			: in string := "")
		is
			use et_board_ops_signal_layers;
			ls : type_layer_status;

			layers_tmp : pac_signal_layers.set;
			error : boolean := false;
		begin
			-- Convert the given status to type_layer_status.
			-- If no status given, assume status ON:
			if status = "" then
				ls := ON;
			else
				ls := to_layer_status (status);
			end if;

			-- Convert the given layer string to
			-- a real set of signal layers;
			layers_tmp := to_signal_layers (
				layers_string, log_threshold + 1, error);

			-- CS: evaluate the error flag

			log (text => "display conductor layer(s) "
				& to_string (layers_tmp) & space & to_string (ls),
				level => log_threshold + 1);

			log_indentation_up;

			display_conductor (module, layers_tmp, ls, log_threshold + 2);

			-- CS exception handler if status is invalid ?

			log_indentation_down;
		end display;


	begin
		log (text => "display conductor/signal layer(s)", level => log_threshold);
		log_indentation_up;

		case cmd_field_count is
			when 5 => display (get_field (cmd, 5)); -- if status is omitted

			when 6 => display (get_field (cmd, 5), get_field (cmd, 6));

			when 7 .. type_field_count'last =>
				command_too_long (cmd, cmd_field_count - 1);

			when others => command_incomplete (cmd);
		end case;

		log_indentation_down;
	end display_conductor;







	procedure display_vias (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level)
	is
		-- Contains the number of fields given by the caller of this procedure:
		cmd_field_count : constant type_field_count := get_field_count (cmd);


		procedure display_vias (
			status	: in string := "")
		is
			ls : type_layer_status;
		begin
			-- Convert the given status to type_layer_status.
			-- If no status given, assume status ON:
			if status = "" then
				ls := ON;
			else
				ls := to_layer_status (status);
			end if;


			log (text => "display vias " & space & to_string (ls),
				level => log_threshold + 1);

			log_indentation_up;

			display_vias (module, ls, log_threshold + 2);

			log_indentation_down;

			-- CS exception handler if status is invalid
		end display_vias;


	begin
		log (text => "display vias", level => log_threshold);
		log_indentation_up;

		case cmd_field_count is
			--when 5 => display_vias (get_field (5)); -- if status is omitted
			--when 6 => display_vias (get_field (5), get_field (6));
			--when 7 .. type_field_count'last => too_long;
			when 4 => display_vias; -- if status is omitted

			when 5 => display_vias (get_field (cmd, 5));

			when 6 .. type_field_count'last =>
				command_too_long (cmd, cmd_field_count - 1);

			when others => command_incomplete (cmd);
		end case;

		log_indentation_down;
	end display_vias;









	procedure display_restrict (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level)
	is
		use et_pcb_signal_layers;
		use et_keywords;

		-- Contains the number of fields given by the caller of this procedure:
		cmd_field_count : constant type_field_count := get_field_count (cmd);



		procedure display_restrict_layer (
			category		: in string; -- route/via
			layers_string	: in string; -- 1, 2, 8, [4-6] ...
			status			: in string := "")
		is
			use et_board_ops_signal_layers;
			ls : type_layer_status;

			layers_tmp : pac_signal_layers.set;
			error : boolean := false;
		begin
			-- Convert the given status to type_layer_status.
			-- If no status given, assume status ON:
			if status = "" then
				ls := ON;
			else
				ls := to_layer_status (status);
			end if;

			-- Convert the given layer string to
			-- a real set of signal layers;
			layers_tmp := to_signal_layers (
				layers_string, log_threshold + 1, error);


			-- Route restrict:
			if category = keyword_route then
				log (text => "display route restrict layer(s) "
					& to_string (layers_tmp) & space & to_string (ls),
					level => log_threshold + 1);

				log_indentation_up;

				display_route_restrict (module, layers_tmp, ls, log_threshold + 2);

				log_indentation_down;


			-- Via restrict:
			elsif category = keyword_via then
				log (text => "display via restrict layer(s) "
					& to_string (layers_tmp) & space & to_string (ls),
					level => log_threshold + 1);

				log_indentation_up;

				display_via_restrict (module, layers_tmp, ls, log_threshold + 2);

				log_indentation_down;


			else
				log (SEVERITY_ERROR, "Expect keyword " &
					enclose_in_quotes (keyword_route) & " or " &
					enclose_in_quotes (keyword_via) & "after noun " &
					to_string (NOUN_RESTRICT) & " !");
				raise constraint_error;
			end if;

			-- CS exception handler if status is invalid
		end display_restrict_layer;


	begin
		log (text => "display restrict layer(s)", level => log_threshold);
		log_indentation_up;


		case cmd_field_count is
			when 6 => display_restrict_layer (
				get_field (cmd, 5), get_field (cmd, 6)); -- if status is omitted

			when 7 => display_restrict_layer (
				get_field (cmd, 5), get_field (cmd, 6), get_field (cmd, 7));

			when 8 .. type_field_count'last =>
				command_too_long (cmd, cmd_field_count - 1);

			when others => command_incomplete (cmd);
		end case;
	end display_restrict;


end et_cp_board_display;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
