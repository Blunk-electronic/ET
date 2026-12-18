------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                        CANVAS FOR SCHEMATIC                              --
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
--                                                                          --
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

with ada.text_io;					use ada.text_io;
with ada.characters.handling;		use ada.characters.handling;
with ada.strings;					use ada.strings;
with ada.directories;

with gdk.types;						use gdk.types;
with gdk.types.keysyms;				use gdk.types.keysyms;
with glib;							use glib;

with gtk.combo_box;

with et_module;						use et_module;
with et_sheets;						use et_sheets;
with et_project;
with et_string_processing;			use et_string_processing;
with et_logging;					use et_logging;



-- with et_pcb_coordinates;
-- with et_terminals;
-- with et_devices;					use et_devices;
--
with et_domains;
with et_coordinates_formatting;		use et_coordinates_formatting;
with et_directions;					use et_directions;
with et_axes;						use et_axes;
with et_cp_schematic;
with et_modes;						--use et_modes;
with et_modes.board;
with et_modes.schematic;

with et_canvas_board;
with et_display.schematic;			--use et_display.schematic;
with et_colors.schematic;

with et_canvas_tool;					use et_canvas_tool;

with et_canvas_schematic_nets;
with et_canvas_schematic_units;
with et_canvas_schematic_netchangers;
with et_canvas_schematic_group;

with et_undo_redo;

with et_schematic_ops_grid;
with et_schematic_ops_sheets;

with et_schematic_ops_groups;
with et_module_clipboard;

with et_system_info;
with et_project_name;
with et_module_write;
with et_module_read;
with et_canvas_schematic_preliminary_object;
with et_cmd_sts;						use et_cmd_sts;
with et_script_processor;


package body et_canvas_schematic is

	-- These flags suppress cb_verb_changed / cb_noun_changed while
	-- update_mode_display (or set_up_noun_combo) is programmatically
	-- syncing the combo boxes to the already-current verb/noun state.
	-- Without this, set_active_id below can synchronously re-fire the
	-- "changed" signal and re-enter the real handlers with state that
	-- has already been updated by the caller (e.g. a keyboard shortcut),
	-- corrupting the per-verb noun memory:
	verb_combo_updating : boolean := false;
	noun_combo_updating : boolean := false;
	noun_handler_connected : boolean := false;


	procedure set_title_bar (
		-- CS project name
		module		: in pac_generic_modules.cursor)
	is
		use et_system_info;
	begin
		main_window.set_title (
			system_name
			& " - SCHEMATIC - "
			-- CS project name
			& to_string (key (module)));
	end set_title_bar;



	-- procedure update_mode_display is
	-- 	use et_modes.schematic;
	--
	-- 	-- Get the current drawing mode
	-- 	v : constant string := to_string (verb);
	-- 	n : constant string := to_string (noun);
	-- 	found_verb : boolean;
	-- 	found_noun : boolean;
	-- begin
	-- 	-- show the drawing mode
	-- 	verb_combo_updating := true;
	-- 	found_verb :=
	-- 		set_active_id (
	-- 			mode_display.cbox_mode_verb,
	-- 			active_id => v);
	-- 	pragma assert (found_verb);
	-- 	verb_combo_updating := false;
	--
	-- 	set_up_noun_combo;
	--
	-- 	noun_combo_updating := true;
	-- 	found_noun :=
	-- 		set_active_id (
	-- 			mode_display.cbox_mode_noun,
	-- 			active_id => n);
	-- 	pragma assert (found_noun);
	-- 	noun_combo_updating := false;
	-- end update_mode_display;



	procedure update_mode_display is
		use et_modes.schematic;

		-- Get the current drawing mode
		v : constant string := to_string (verb);
		n : constant string := to_string (noun);
		unused_found : boolean;
	begin
		-- show the drawing mode
		verb_combo_updating := true;
		unused_found :=
			set_active_id (
				mode_display.cbox_mode_verb,
				active_id => v);
		verb_combo_updating := false;

		noun_combo_updating := true;
		unused_found :=
			set_active_id (
				mode_display.cbox_mode_noun,
				active_id => n);
		noun_combo_updating := false;
	end update_mode_display;



	procedure compute_bounding_box (
		abort_on_first_error	: in boolean := false;
		ignore_errors			: in boolean := false;
		test_only				: in boolean := false)
	is separate;




	procedure zoom_to_fit_all is
		-- debug : boolean := true;
		debug : constant boolean := false;
	begin
		-- put_line ("zoom_to_fit");

		-- Reset the translate-offset:
		T := (0.0, 0.0);

		-- Compute the new bounding-box. Update global
		-- variable bounding_box:
		compute_bounding_box;

		-- In order to simulate a violation of the maximal
		-- size of the bounding-box try this:
		-- compute_bounding_box (ignore_errors => true);
		-- compute_bounding_box (test_only => true, ignore_errors => true);

		-- Compute the new base-offset. Update global variable F:
		set_base_offset;

		-- Since the bounding_box has changed, the scrollbars
		-- must be reinitialized:
		set_initial_scrollbar_settings;

		-- Calculate the zoom factor that is required to
		-- fit all objects into the scrolled window:
		S := get_ratio (bounding_box);



		if debug then
			put_line (" S: " & type_zoom_factor'image (S));
		end if;

		update_zoom_display;


		-- Calculate the translate-offset that is required to
		-- "move" all objects to the center of the visible area:
		center_to_visible_area (bounding_box);

		backup_visible_area (bounding_box);

		-- Schedule a redraw of the canvas:
		refresh;
	end zoom_to_fit_all;




	procedure cb_zoom_to_fit (
		button : access gtk_button_record'class)
	is
		pragma unreferenced (button);
		-- debug : boolean := true;
		unused_debug : boolean := false;
	begin
		put_line ("cb_zoom_to_fit");

		zoom_to_fit_all;
	end cb_zoom_to_fit;




	procedure cb_zoom_area (
		button : access gtk_button_record'class)
	is
		pragma unreferenced (button);
		use et_modes.schematic;

		-- debug : boolean := true;
		unused_debug : boolean := false;
	begin
		put_line ("cb_zoom_area (schematic)");

		reset_verb_and_noun;
		update_mode_display;

		zoom_area.active := true;
	end cb_zoom_area;




	procedure set_up_command_buttons is
	begin
		put_line ("set_up_command_buttons (schematic)");

		-- Connect button signals with subprograms:

		button_zoom_fit.on_clicked (cb_zoom_to_fit'access);
		-- button_zoom_fit.on_clicked (access_cb_zoom_to_fit);

		button_zoom_area.on_clicked (cb_zoom_area'access);

	end set_up_command_buttons;




	function cb_window_key_pressed (
		window	: access gtk_widget_record'class;
		event	: gdk_event_key)
		return boolean
	is
		pragma unreferenced (window);
		event_handled : boolean := false;

		-- If event_handled is true then
		-- this event is not passed further
		-- to widgets down the chain.
		-- Prosssing the event stops here.

		use gdk.types;
		use gdk.types.keysyms;

		key_ctrl	: constant gdk_modifier_type := event.state and control_mask;
		unused_key_shift	: gdk_modifier_type := event.state and shift_mask;
		key			: constant gdk_key_type := event.keyval;



		-- This procedure contains all the actions required
		-- to set the focus on the canvas:
		-- procedure focus_canvas is begin
		--	backup_scrollbar_settings;
		--	canvas.grab_focus;
		--	restore_scrollbar_settings;
		--	status_clear;
		-- end focus_canvas;


		-- This procedure contains all the actions required
		-- to set the focus on the console:
		procedure focus_console is begin
			console.grab_focus;
			set_status ("enter command");
		end focus_console;


	begin
		-- Output the the gdk_key_type (which is
		-- just a number (see gdk.types und gdk.types.keysyms)):

		put_line ("cb_window_key_pressed (schematic)"
			& " key " & gdk_key_type'image (event.keyval));


		if key_ctrl = control_mask then
			case key is

				when others => null;
			end case;

		else
			case key is

				-- If the operator presses F2 then change the primary tool:
				when GDK_F2 =>
					change_primary_tool;
					event_handled := true; -- event handled


				-- If the operator presses F3 then set the focus to the console:
				when GDK_F3 =>
					focus_console;
					event_handled := true;

				-- If the operator presses F4 then set the focus to the canvas:
				when GDK_F4 =>
					focus_canvas;
					status_clear;
					event_handled := true;


				when GDK_F5 =>
					zoom_to_fit_all;

					-- Do not pass this event further
					-- to widgets down the chain.
					-- Prosssing the event stops here.
					event_handled := true;


				-- Switch between modules:
				when GDK_F11 =>
					switch_module (PREVIOUS);
					event_handled := true;

				when GDK_F12 =>
					switch_module (NEXT);
					event_handled := true;



				when GDK_ESCAPE =>
					reset;

					-- No more actions required:
					event_handled := true;


				-- Other key events are propagated further:
				when others =>
					-- focus_canvas;
					event_handled := false;

			end case;
		end if;

		return event_handled;
	end cb_window_key_pressed;





	procedure set_up_main_window is begin
		log (text => "set_up_main_window (schematic)", level => log_threshold);

		main_window.on_key_press_event (cb_window_key_pressed'access);

		set_up_command_buttons;
	end set_up_main_window;






	procedure draw_drawing_frame is separate;

	procedure draw_units is separate;

	procedure draw_nets is separate;

	procedure draw_netchangers is separate;

	procedure draw_texts is separate;

	procedure draw_submodules is separate;




	function cb_draw (
		canvas		: access gtk_widget_record'class;
		context_in	: in cairo.cairo_context)
		return boolean
	is
		use cairo;
		use et_display.schematic;

		event_handled : constant boolean := true;
	begin
		-- new_line;
		-- put_line ("cb_draw (schematic) " & image (clock));

		-- Update the global context:
		context := context_in;


		set_operator (context, cairo_operator_over); -- default anyway

		-- These operators are not useful:
		-- set_operator (context, cairo_operator_add); -- might be usefule
		-- set_operator (context, cairo_operator_xor); -- nogo
		-- set_operator (context, cairo_operator_saturate); -- nogo
		-- set_operator (context, cairo_operator_dest_over); -- nogo
		-- See www.cairographics.org/operators

		-- Update the global visible_area:
		visible_area := get_visible_area (canvas);
		-- put_line (" visible " & to_string (visible_area));




		-- Set the background color:
		set_source_rgb (context,
			color_background.red, color_background.green, color_background.blue);

		paint (context);



		-- The ends of all kinds of lines are round:
		set_line_cap (context, cairo_line_cap_round);

		draw_grid;
		draw_drawing_origin;


		-- Compute the displacement in case objects are being moved or dragged.
		-- Other objects could be dragged along if they are attached to the
		-- primary object.
		-- The displacement is requred for secondary objects which are
		-- dragged or moved along with the primary object:
		object_displacement := get_object_tool_position - object_original_position;
		-- put_line ("object_displacement " & to_string (object_displacement));


		draw_drawing_frame;

		draw_units;
		draw_netchangers;


		if nets_enabled then
			draw_nets;
		end if;


		if texts_enabled then
			draw_texts;
		end if;


		-- CS if submodules_enabled ?
		draw_submodules;


		draw_cursor;

		-- In case a zoom-area or a group-area
		-- is being defined, then draw it:
		draw_zoom_area;
		draw_group_area;

		return event_handled;
	end cb_draw;



-- VERB / NOUN:

	procedure cb_verb_changed (
		self : access gtk.combo_box.gtk_combo_box_record'class)
	is
		use et_modes.schematic;
	begin
		if verb_combo_updating then
			return;
		end if;

		put_line ("cb_verb_changed");

		-- Remember the noun of the verb being left so it can be
		-- restored the next time this verb is selected:
		noun_last (verb) := noun;

		set_verb (to_verb (self.get_active_id));
		set_up_noun_combo;
	end cb_verb_changed;

	procedure set_up_verb_combo is
		use et_modes.schematic;
		use pac_canvas;
	begin
		for verb in type_verb loop
			mode_display.cbox_mode_verb.append (
				id		=> to_string (verb),
				text	=> to_string (verb));
		end loop;

		mode_display.cbox_mode_verb.on_changed (
			call  => cb_verb_changed'access,
			after => true);
	end set_up_verb_combo;


	procedure cb_noun_changed (
		self : access gtk.combo_box.gtk_combo_box_record'class)
	is
		use et_modes.schematic;
	begin
		if noun_combo_updating then
			return;
		end if;

		put_line ("cb_noun_changed");
		set_noun (to_noun (self.get_active_id));
	end cb_noun_changed;

	procedure set_up_noun_combo is
		use et_modes.schematic;
		use pac_canvas;

		unused_found : boolean;
	begin
		noun_combo_updating := true;

		mode_display.cbox_mode_noun.remove_all;

		for noun in type_noun loop
			if show_nouns_for_verb (verb) (noun) then
				mode_display.cbox_mode_noun.append (
					id		=> to_string (noun),
					text	=> to_string (noun));
			end if;
		end loop;

		unused_found :=
			mode_display.cbox_mode_noun.set_active_id (
				active_id	=> to_string (noun_last (verb)));
		pragma assert (unused_found);

		-- Keep the internal noun state in sync with what was just
		-- restored on the combo box (cb_noun_changed is suppressed
		-- below while noun_combo_updating is true):
		set_noun (noun_last (verb));

		noun_combo_updating := false;

		if not noun_handler_connected then
			on_changed (
				mode_display.cbox_mode_noun,
				call  => cb_noun_changed'access,
				after => true);

			noun_handler_connected := true;
		end if;
	end set_up_noun_combo;



-- UNDO / REDO:

	procedure undo is
		use et_undo_redo;
		message : type_undo_message;
	begin
		-- put_line ("schematic undo");
		undo (message, log_threshold + 1);

		-- Show the undo-message in the status bar:
		set_status (to_string (message));

		redraw;
	end undo;




	procedure redo is
		use et_undo_redo;
		message : type_redo_message;
	begin
		-- put_line ("schematic redo");
		redo (message, log_threshold + 1);

		-- Show the redo-message in the status bar:
		set_status (to_string (message));

		redraw;
	end redo;







-- RESET:

	procedure reset is
		use et_modes;
		use et_modes.schematic;
		use et_canvas_schematic_nets;
		use et_canvas_schematic_units;
		use et_canvas_schematic_netchangers;


		-- Do a level 1 reset. This is a partly reset:
		procedure level_1 is begin
			log (text => "level 1", level => log_threshold + 1);

			reset_edit_process_running;
			reset_request_clarification;
			reset_finalizing_granted;

			-- Clear the status bar:
			status_clear;

			-- CS; It seems to be correct not to
			-- clear existing groups here. This way a group
			-- remains active so that further operations
			-- like dragging are possible. This assumption
			-- must be verified:
--			-- Reset the status of objects in schematic
--			-- and board editor.
--			-- This has also the effect of clearing existing
--			-- groups:
--			et_schematic_ops_groups.reset_objects (
--				active_module, log_threshold + 1);
--
--			et_board_ops_groups.reset_objects (
--				active_module, log_threshold + 1);


			-- Mark preview data as invalid:
			unit_add.valid := false;
			unit_fetch.valid := false;
			netchanger_add.valid := false;

			reset_preliminary_segment;
			-- after move/drag/draw of a net segment

			-- Abort area and group select operations:
			reset_zoom_area;
			reset_group_area_keyboard;



			set_group_not_moving;

			-- Clear all "moving"-flags:
			et_schematic_ops_groups.set_group_as_not_moving (
				active_module, log_threshold);


			set_group_not_being_copied;


			-- Depending on the current verb and noun
			-- specific reset actions are required:
			-- CS: Move other actions of this procedure
			-- to the case construct below:
			case verb is
				when VERB_PASTE =>

					case noun is
						when NOUN_GROUP =>
							set_group_not_being_pasted;
							reset_verb_and_noun;
							update_mode_display;

						when others =>
							null; -- CS
					end case;

				when others =>
					null; -- CS
			end case;


			pac_device_ops.reset_window_open_flags;

			pac_net_ops.rename_window_open := false;
		end level_1;



		-- Do a level 2 reset. This is a full reset:
		procedure level_2 is
			use et_module_clipboard;
		begin
			level_1;

			log (text => "level 2", level => log_threshold + 1);

			reset_verb_and_noun;
			update_mode_display;

			reset_copy_to_clipboard;

			reset_group_area_mouse; -- abort a define-group operation

			reset_unit_add; -- after adding a device
			reset_unit_fetch; -- after fetchung a unit
			reset_netchanger_add; -- after adding or copying a netchanger

			status_enter_verb;

			clear_out_properties_box;
			box_package_variant_active := false;

			reset_editing_process;
		end level_2;



	begin
		log (text => "RESET (schematic)", level => log_threshold + 1);
		log_indentation_up;

		expect_entry := expect_entry_default; -- expect a verb

		-- Count the number of ESC hits:
		escape_key_pressed;


		-- Verb and noun remain as they are
		-- so that the mode is unchanged.

		case get_escape_counter is
			when 0 => null;

			when 1 =>
				case verb is
					-- CS

					when others => level_1;
				end case;

			when 2 =>
				level_2;

		end case;

		log_indentation_down;

		redraw_schematic;
		redraw_board;
	end reset;








	procedure save_module is
		use ada.directories;
		use et_project_name;
		use et_project;
		-- use et_module_ops;
		use et_module_write;

		-- Backup the current directory (like /home/user/et/blood_sample_analyzer):
		cur_dir_bak : constant string := current_directory;
	begin
		-- NOTE: We are not in the project directory yet but
		-- in its parent directory.

		-- Change into the directory of the current project:
		set_directory (to_string (active_project));

		-- Save the module with its own name:
		write_module (
			module_cursor	=> active_module,
			log_threshold	=> log_threshold + 1);

		-- Return to previous directory:
		set_directory (cur_dir_bak);

		-- Show a brief message in the schematic status bar:
		set_status (status_text_module_saved);

		-- Show a brief message in the board status bar:
		et_canvas_board.pac_canvas.set_status (status_text_module_saved);
	end save_module;










	procedure key_pressed (
		key			: in gdk_key_type;
		key_shift	: in gdk_modifier_type)
	is separate;



	function cb_canvas_key_pressed (
		canvas	: access gtk_widget_record'class;
		event	: gdk_event_key)
		return boolean
	is
		pragma unreferenced (canvas);
		event_handled : constant boolean := true;

		use gdk.types;
		use gdk.types.keysyms;

		key_ctrl	: constant gdk_modifier_type := event.state and control_mask;
		key_shift	: constant gdk_modifier_type := event.state and shift_mask;
		key			: constant gdk_key_type := event.keyval;


		-- Advances to next grid density up or down:
		procedure set_grid is
			use et_schematic_geometry.pac_grid;
		begin
			case key is
				when GDK_Shift_L =>
					next_grid_density (grid, GRID_UP);

				when GDK_Shift_R =>
					next_grid_density (grid, GRID_DOWN);

				when others => null;
			end case;

			update_grid_display;
			refresh;
		end set_grid;


	begin
		-- Output the the gdk_key_type (which is
		-- just a number (see gdk.types und gdk.types.keysyms)):

		put_line ("cb_canvas_key_pressed (schematic)"
			& " key " & gdk_key_type'image (event.keyval));

		if key_ctrl = control_mask then
			case key is
				-- Zoom in/out on ctrl and +/- key:
				when GDK_KP_ADD | GDK_PLUS =>
					zoom_on_cursor (ZOOM_IN);


				-- Zoom on cursor:
				when GDK_KP_SUBTRACT | GDK_MINUS =>
					zoom_on_cursor (ZOOM_OUT);


				-- Advance to next grid density on ctrl and shift
				when GDK_Shift_L | GDK_Shift_R => -- CS: ALT key ?
					set_grid;


				-- Undo the last operation on ctrl-z
				when GDK_LC_z =>
					undo;

				-- Redo the last operation on ctrl-y
				when GDK_LC_y => -- CS shift + ctrl-z
					redo;


				-- Save the module on ctrl-s or ctrl-S:
				when GDK_LC_s | GDK_s =>
					save_module;


				when others => null;
			end case;


		else
			case key is
				when GDK_ESCAPE =>
					reset;

				when GDK_Right =>
					move_cursor (DIR_RIGHT);

				when GDK_Left =>
					move_cursor (DIR_LEFT);

				when GDK_Up =>
					move_cursor (DIR_UP);

				when GDK_Down =>
					move_cursor (DIR_DOWN);

				when GDK_HOME | GDK_KP_HOME =>
					-- Move the cursor to the grid point that
					-- is nearest to the center of the visible area:
					put_line ("move cursor to center");
					move_cursor (snap_to_grid (get_center (visible_area)));
					refresh;

				-- Advance to next sheet:
				when GDK_KP_Add =>
					if active_sheet < type_sheet'last then
						active_sheet := active_sheet + 1;
						update_sheet_number_display;
						refresh;
					end if;

				-- Advance to previous sheet:
				when GDK_KP_Subtract =>
					if active_sheet > sheet_default then
						active_sheet := active_sheet - 1;
						update_sheet_number_display;
						refresh;
					end if;


				when others =>
					key_pressed (key, key_shift);

			end case;
		end if;

		return event_handled;
	end cb_canvas_key_pressed;







-- MOUSE BUTTON PRESSED

	procedure button_pressed (
		event	: in type_mouse_event)
	is separate;



	function cb_canvas_button_pressed (
		canvas	: access gtk_widget_record'class;
		event	: gdk_event_button)
		return boolean
	is
		pragma unreferenced (canvas);
		event_handled : constant boolean := true;

		mouse_event : type_mouse_event;
	begin
		-- put_line ("cb_canvas_button_pressed (schematic)");

		mouse_event := get_mouse_button_pressed_event (event);

		button_pressed (mouse_event);

		return event_handled;
	end cb_canvas_button_pressed;








-- MOUSE BUTTON RELEASED

	-- CS procedure button_released (
	--	event	: in type_mouse_event)
	-- is separate;



	function cb_canvas_button_released (
		canvas	: access gtk_widget_record'class;
		event	: gdk_event_button)
		return boolean
	is
		pragma unreferenced (canvas);
		event_handled : constant boolean := true;

		unused_mouse_event : type_mouse_event;

		unused_debug : boolean := false;


		-- This procedure is called if a define-group-operation
		-- is in progress:
		procedure handle_group_operation is
			use et_modes;
			use et_modes.schematic;
			use et_schematic_ops_groups;
		begin
			-- If a group is being defined, then
			-- the release of the button finishes the group
			-- operation. The variable group_area provides
			-- the selected area:
			if verb = VERB_DEFINE and noun = NOUN_GROUP then

				-- Define the group according to the
				-- variable group_area:
				define_group_rectangular (active_module, active_sheet,
					group_area_mouse.area, log_threshold);

				reset_group_area_mouse; -- clean up

				-- Once the group has been defined,
				-- the verb-noun mechanism must be reset:
				expect_entry := expect_entry_default; -- expect a verb
				reset_verb_and_noun;
				update_mode_display;
			end if;
		end handle_group_operation;


	begin
		-- put_line ("cb_canvas_button_released (schematic)");

		unused_mouse_event := get_mouse_button_released_event (event);

		-- CS button_released (mouse_event);

		handle_group_operation;

		return event_handled;
	end cb_canvas_button_released;








-- MOUSE MOVED

	procedure mouse_moved (
		point	: in type_vector_model)
	is separate;


	function cb_canvas_mouse_moved (
		canvas	: access gtk_widget_record'class;
		event	: gdk_event_motion)
		return boolean
	is
		pragma unreferenced (canvas);
		event_handled : constant boolean := true;

		mp : type_vector_model;
	begin
		-- put_line ("cb_canvas_mouse_moved (schematic)");

		-- Get from the mouse event the model point:
		mp := get_mouse_moved_event (event);

		mouse_moved (mp);

		return event_handled;
	end cb_canvas_mouse_moved;



	procedure set_up_canvas is begin
		put_line ("set_up_canvas (schematic)");

		-- Connect signals:

		canvas.on_draw (cb_draw'access);
		-- NOTE: No context is declared here, because the canvas widget
		-- passes its own context to the callback procedure cb_draw.


		canvas.on_key_press_event (cb_canvas_key_pressed'access);

		canvas.on_button_press_event (cb_canvas_button_pressed'access);
		canvas.on_button_release_event (cb_canvas_button_released'access);

		canvas.on_motion_notify_event (cb_canvas_mouse_moved'access);
	end set_up_canvas;




	procedure update_sheet_number_display is
		unused_found : boolean;
	begin
		unused_found :=
			set_active_id (
				cbox_sheet,
				active_id => to_string (active_sheet));
	end update_sheet_number_display;


	procedure cb_sheet_change (
		self : access gtk.combo_box.gtk_combo_box_record'class)
	is
	begin
		active_sheet := to_sheet (self.get_active_id);
		refresh;
	end cb_sheet_change;


	procedure build_sheet_number_display is
		use et_schematic_ops_sheets;
		spacing : constant gint := 10;
	begin
		gtk_new_vbox (box_sheet);
		set_spacing (box_sheet, spacing);
		pack_start (box_v1, box_sheet, expand => false);

		gtk_new (label_sheet, "SHEET (KEYPAD +/-)");
		pack_start (box_sheet, label_sheet, expand => false);

		gtk_new (cbox_sheet);
		pack_start (box_sheet, cbox_sheet);

		for sheet in type_sheet'first .. get_sheet_count (active_module) loop
			cbox_sheet.append (
				id		=> to_string (sheet),
				text	=> to_string (sheet));
		end loop;

		set_wrap_width (
			cbox_sheet,
			width => 10);

		on_changed (
			cbox_sheet,
			call	=> cb_sheet_change'access,
			after	=> true);
	end build_sheet_number_display;






-- REDRAW / REFRESH:

	procedure redraw_schematic is begin
		refresh;
	end redraw_schematic;


	procedure redraw_board is begin
		et_canvas_board.pac_canvas.refresh;
	end redraw_board;


	procedure redraw is begin
		redraw_schematic;
		redraw_board;
	end redraw;






-- MODULE SELECT:


	procedure update_schematic_editor is
		use et_schematic_ops_grid;
	begin

		-- Show the module name in the title bar of
		-- the schematic editor:
		set_title_bar (active_module);

		grid := get_grid (active_module, log_threshold + 1);
		update_grid_display;

		update_sheet_number_display;

		-- CS Init defaults of property bars in schematic.

		-- CS
		-- zoom-fit ?
		-- move cursor home ?
		-- set sheet ?
		-- displayed objects, layers, ... ?
		-- These things could be stored in the database in the future
		-- so that they can be applied as soon as a module is selected.
	end update_schematic_editor;




	procedure switch_module (
		sel : in type_module_select)
	is
		-- use ada.containers;
		-- module_ct : count_type;

	begin
		--put_line ("switch_module");

		-- module_ct := pac_generic_modules.length (generic_modules);
		-- put_line ("module count" & count_type'image (module_ct));

		-- CS force a full reset (call procedure reset)

		case sel is
			when NEXT =>
				-- Advance to next module:
				active_module := pac_generic_modules.next (active_module);

				-- If there is no next module, select first module:
				if active_module = pac_generic_modules.no_element then
					-- put_line ("no next");
					active_module := generic_modules.first;
				end if;

			when PREVIOUS =>
				-- Advance to previous module:
				active_module := pac_generic_modules.previous (active_module);

				-- If there is no previous module, select last module:
				if active_module = pac_generic_modules.no_element then
					active_module := generic_modules.last;
				end if;
		end case;


		--put_line (to_string (key (active_module)));

		-- Switch module in schematic and board editor:
		update_schematic_editor;
		et_canvas_board.update_board_editor;

		redraw; -- schematic and board
	end switch_module;




	procedure set_module (
		module	: in type_module_name)  -- motor_driver
	is
		use et_module_read;
		cursor : constant pac_generic_modules.cursor := find (generic_modules, module);
	begin
		-- CS force a full reset (call procedure reset)

		-- If module already loaded in collection of generic modules, set the active_module:
		if cursor /= pac_generic_modules.no_element then
			active_module := cursor;
		else
			-- If module not loaded yet, read it and store it in collection of generic modules:
			read_module (
				file_name		=> append_extension (to_string (module)),
				log_threshold	=> log_threshold + 1);

		end if;

		-- CS exception handler could catch semantic_error_1 and show
		-- a list of available modules (which are inside the project directory)
		-- in the status bar.
	end set_module;




	procedure connect_console is begin
		-- Connect to the on_activate signal of the
		-- entry (which is a child of console):
		gtk_entry (console.get_child).on_activate
			(execute_command'access); -- on hitting enter

	end connect_console;





	procedure execute_script_console (
		script : in type_script_name)
	is
		use ada.directories;
		use et_project_name;
		use et_cp_schematic;
		use et_project;
		use et_domains;

		-- We compose a command that executes a script
		-- like "schematic motor_driver execute script my_script.scr:
		line_as_typed_by_operator : constant string :=
			to_lower (to_string (DOM_SCHEMATIC)) & space &
			get_active_module & space &
			"execute" & space & "script" & space &
			to_string (script); -- "my_script.scr"

		fields : et_string_processing.type_fields_of_line;

		-- The single command to be executed:
		single_cmd : type_single_cmd;

		-- The command launches a script. Change into the project directory.
		-- The current directory is the parent directory of the active project.
		-- Example: The current directory is /home/user/my_projects . The directory
		--  of the current project is /home/user/my_projects/blood_sample_analyzer.
		--  Executing a script requires changing into the project directory blood_sample_analyzer.

		-- Backup the current directory (like /home/user/my_projects):
		cur_dir_bak : constant string := current_directory;

	begin

		log (text => "executing script (in schematic domain) "
			 & enclose_in_quotes (line_as_typed_by_operator),
			 level => log_threshold);

		log_indentation_up;

		-- Store the command in the command history:
	-- CS console.prepend_text (line_as_typed_by_operator);

		fields := read_line (
			line			=> line_as_typed_by_operator,
			number			=> 1,  -- this is the one and only line
			comment_mark	=> et_script_processor.comment_mark,
			delimiter_wrap	=> true, -- strings are enclosed in quotations
			ifs			=> space); -- fields are separated by space

		--log (text => "full command " & enclose_in_quotes (to_string (cmd)), level => log_threshold + 1);

		set_directory (to_string (active_project));

		-- Execute the schematic command.
		-- Since the command is launched from inside the schematic
		-- editor, its origin must be set accordingly:
		set_fields (single_cmd, fields);
		set_origin (single_cmd, ORIGIN_CONSOLE);
		execute_schematic_command (active_module, single_cmd, log_threshold);

		-- Return to previous directory (like  /home/user/my_projects):
		set_directory (cur_dir_bak);

		-- The majority of commands requires refreshing the schematic and board drawing.

		-- refresh schematic and board
	-- CS redraw;
		--redraw (canvas);
		--et_canvas_board.pac_canvas.redraw (et_canvas_board.pac_canvas.canvas);

		-- CS output error message in gui

		-- Once the script has been executed, reset
		-- verb and noun in all domains:
		log (text => "reset verb and noun in all domains", level => log_threshold);
		et_modes.board.reset_verb_and_noun;
		et_modes.schematic.reset_verb_and_noun;
		-- CS other domains ?

		log_indentation_down;


	exception when others =>

		-- Return to previous directory (like  /home/user/my_projects):
		set_directory (cur_dir_bak);

		log_indentation_down;
	end execute_script_console;





	procedure execute_command (self : access gtk_entry_record'class) is
		use ada.directories;
		use et_project_name;
		use et_cp_schematic;
		use et_project;
		use et_domains;

		-- The operator enters a command like "rename device R1 R2".
		-- The operator is not required to type domain and module name.
		-- Since we are editing a schematic, the domain and module name itelf
		-- are known. By prepending domain and module name here the full
		-- command after this declaration will be "schematic led_driver rename device R1 R2".
		line_as_typed_by_operator : constant string :=
			to_lower (to_string (DOM_SCHEMATIC)) & space &
			get_active_module & space &
			get_text (self);

		fields : et_string_processing.type_fields_of_line;

		-- The command to be executed:
		single_cmd : type_single_cmd;

		-- The command might launch a script. To prepare for this case we must change
		-- into the project directory. The current directory is the parent directory
		-- of the active project.
		-- Example: The current directory is /home/user/my_projects . The directory
		--  of the current project is /home/user/my_projects/blood_sample_analyzer.
		--  Executing scripts requires changing into the project directory blood_sample_analyzer.

		-- Backup the current directory (like /home/user/my_projects):
		cur_dir_bak : constant string := current_directory;
	begin

		log (text => "executing command " & enclose_in_quotes (get_text (self)), level => log_threshold);
		log_indentation_up;

		-- Store the latest command in the command history:
		console.prepend_text (get_text (self));

		fields := read_line (
			line			=> line_as_typed_by_operator,
			number			=> 1,  -- this is the one and only line
			comment_mark	=> et_script_processor.comment_mark,
			delimiter_wrap	=> true, -- strings are enclosed in quotations
			ifs			=> space); -- fields are separated by space

		--log (text => "full command " & enclose_in_quotes (to_string (cmd)), level => log_threshold + 1);

		log (text => "changing to directory " &
				enclose_in_quotes (to_string (active_project)) & " ...",
			level => log_threshold + 1);

		set_directory (to_string (active_project));

		-- Compose and execute the schematic command.
		-- Since it is launched from inside the board editor
		-- its origin is set accordingly:
		set_fields (single_cmd, fields);
		set_origin (single_cmd, ORIGIN_CONSOLE);
		execute_schematic_command (active_module, single_cmd, log_threshold);

		-- Return to previous directory (like  /home/user/my_projects):
		log (text => "returning to directory " & enclose_in_quotes (cur_dir_bak) & " ...",
			level => log_threshold + 1);

		set_directory (cur_dir_bak);

		-- The majority of commands requires refreshing both
		-- the schematic and board:
		redraw;


		-- CS output error message in gui

		log_indentation_down;

	exception when others =>

		-- Return to previous directory (like  /home/user/my_projects):
		log (text => "returning to directory " & enclose_in_quotes (cur_dir_bak) & " ...",
			level => log_threshold + 1);

		set_directory (cur_dir_bak);

		log_indentation_down;
	end execute_command;






-- GROUP OFFSET:

	function get_group_offset_on_paste
		return et_schematic_geometry.pac_geometry_2.type_vector_model
	is
		use et_schematic_ops_groups;
	begin
		return (get_primary_tool_position
			- get_place (group_reference_point));
	end get_group_offset_on_paste;


end et_canvas_schematic;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
