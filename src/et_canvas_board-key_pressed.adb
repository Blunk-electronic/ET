------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                           CANVAS FOR BOARD                               --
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
--
-- To Do:
-- - call operations in route and via restrict layers
--
--

-- with ada.text_io;			use ada.text_io;
with et_canvas_tool;					use et_canvas_tool;

with et_board_ops_fill_zones;
with et_board_ops_ratsnest;
with et_board_verb_noun_keys;			use et_board_verb_noun_keys;

with et_ratsnest;


separate (et_canvas_board)


procedure key_pressed (
	key			: in gdk_key_type;
	key_shift	: in gdk_modifier_type)
is
	pragma unreferenced (key_shift);
	use gdk.types;

	use et_modes;
	use et_modes.board;



	point : constant type_vector_model := get_cursor_position;



	procedure add is
		use et_canvas_board_devices;
	begin
		case key is
			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (et_canvas_board_devices.status_add_device);

				-- When adding devices, we enforce the default grid
				-- and snap the cursor position to the default grid:
				reset_grid_and_cursor;

				-- open package model selection
				show_package_model_selection;


			-- If space pressed, then the operator wishes to operate via keyboard:
			when key_space =>
				case noun is

					when NOUN_DEVICE =>
						if device_add.valid then
							-- When adding devicess, we enforce the default grid
							-- and snap the cursor position to the default grid:
							reset_grid_and_cursor;

							-- If a package model has been selected, then
							-- a device will be dropped at the current
							-- cursor position. The properties of the new device
							-- are taken from the preliminary device_add:
							add_non_electrical_device (get_cursor_position);
						end if;

					when others => null;
				end case;


			-- If the operator wants to rotate the device
			-- being added, then add 90 degrees to the
			-- temporaily unit:
			when key_verb_rotate =>
				case noun is
					when NOUN_DEVICE =>
						put_line ("rotate");
						rotate_device_add;

					when others => null;
				end case;


			when others => null;
		end case;
	end add;





	procedure clear_group is
		use et_board_ops_groups;
	begin
		case key is
			-- EVALUATE KEY FOR NOUN:
			when key_noun_group =>
				set_noun (NOUN_GROUP);
				-- CS set_status
				reset_objects (active_module, log_threshold + 1);

			when others => null;
		end case;
	end clear_group;








	procedure define_group is
		-- This procedure is called each time the operator presses
		-- the space-key. How often the key is pressed is counted
		-- in variable group_area_keyboard.key_counter. After the
		-- second key-press event, the group_area_keyboard should
		-- be valid and will be passed to the actual define-group
		-- operation for further actions down the chain:
		procedure define_group_keyboard is
			use et_board_ops_groups;
			ready : boolean := false;
		begin
			-- Evaluate the cursor position (twice) and
			-- store it in group_area_keyboard.
			set_select_area_keyboard (point, group_area_keyboard,
				ready, log_threshold + 1);

			-- If a useful area is the result, then the ready-flag
			-- is set so that the group area can be passed on
			-- to further operations down the chain:
			if ready then
				define_group_rectangular (
					module_cursor	=> active_module,
					area			=> group_area_keyboard.area,
					log_threshold	=> log_threshold + 1);

			end if;
		end define_group_keyboard;


	begin
		case key is
			-- EVALUATE KEY FOR NOUN:
			when key_noun_group =>
				set_noun (NOUN_GROUP);
				-- CS set_status (hints on how to define the group
				-- via mouse or keyboard)

				-- This signals the subprograms
				-- that handle mouse-button-press/release
				-- events that a group is being defined:
				group_area_mouse.active := true;


			-- If space pressed, then the operator wishes
			-- to operate via keyboard:
			when key_space =>
				case noun is
					when NOUN_GROUP =>
						-- When a group is defined via cursor and
						-- keyboard, then the first corner
						-- of the group area is set on pressing
						-- the space-key 1st. Then the operator
						-- moves the cursor to the second corner
						-- of the area and presses space again.
						-- So this call is executed twice:
						define_group_keyboard;
						-- NOTE: This is not about visualizing the
						-- group-area while it is being set on the
						-- canvas. The visualizing mechanism can be
						-- found in the generic package et_canvas
						-- procedures move_cursor and draw_group_area.

					when others => null;
				end case;


			when others => null;
		end case;
	end define_group;








	procedure clear_zones is
		use et_board_ops_fill_zones;
	begin
		case key is
			when key_noun_zone =>
				set_noun (NOUN_ZONE);
				clear_zones (active_module, log_threshold + 1);

				set_status ("conductor zones cleared");

			when others => status_noun_invalid;
		end case;
	end clear_zones;






	procedure copy is
		use et_module_clipboard;
	begin
		case key is
			when key_noun_group =>
				set_noun (NOUN_GROUP);
				set_status (et_canvas_board_group.status_copy_group);

				-- When copying groups, we enforce the default grid
				-- and snap the cursor position to the default grid:
				reset_grid_and_cursor;


			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (et_canvas_board_devices.status_copy);


			when key_noun_via =>
				set_noun (NOUN_VIA);
				set_status (et_canvas_board_vias.status_copy_via);


			-- If space pressed then the operator wishes to
			-- operate by keyboard:
			when key_space =>
				case noun is
					when NOUN_GROUP =>
						-- When copying a group, we enforce the default grid
						-- and snap the cursor position to the default grid:
						reset_grid_and_cursor;

						if copy_to_clipboard then
							et_canvas_board_group.copy_group_to_clipboard (
								get_cursor_position);
						else
							et_canvas_board_group.copy_group (
								KEYBOARD, get_cursor_position);
						end if;


					when NOUN_DEVICE =>
						et_canvas_board_devices.copy_object (KEYBOARD, point);


					when NOUN_VIA =>
						et_canvas_board_vias.copy_object (KEYBOARD, point);

					when others => null;
				end case;


			-- If the operator wants to use the
			-- clipboard for copying a group:
			when key_to_clipboard =>
				case noun is
					when NOUN_GROUP =>
						toggle_copy_to_clipboard;

						-- CS: move this stuff to toggle_copy_to_clipboard ?:
						if copy_to_clipboard_enabled then
							set_status ("copy to clipboard");
						else
							status_clear;
						end if;

					when others => null;
				end case;


			-- If page down pressed, then the operator is clarifying:
			when key_clarify =>
				case noun is
					when NOUN_DEVICE =>
						if clarification_pending then
							et_canvas_board_devices.clarify_object;
						end if;

					when others => null;
				end case;


			when others => status_noun_invalid;
		end case;
	end copy;






	procedure delete is
		use et_ripup;
	begin
		case key is
			when key_noun_group =>
				set_noun (NOUN_GROUP);
				-- CS set_status
				et_board_ops_groups.delete_group (
					module_cursor	=> active_module,
					log_threshold	=> log_threshold + 1);

			when key_noun_assy =>
				set_noun (NOUN_ASSY);
				set_status (et_canvas_board_assy_doc.status_delete_object);

			when key_noun_silkscreen =>
				set_noun (NOUN_SILKSCREEN);
				set_status (et_canvas_board_silkscreen.status_delete_object);

			when key_noun_stopmask =>
				set_noun (NOUN_STOPMASK);
				set_status (et_canvas_board_stopmask.status_delete_object);

			when key_noun_stencil =>
				set_noun (NOUN_STENCIL);
				set_status (et_canvas_board_stencil.status_delete_object);

			when key_noun_keepout =>
				set_noun (NOUN_KEEPOUT);
				set_status (et_canvas_board_keepout.status_delete_object);

			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (et_canvas_board_devices.status_delete_device);

				-- NOTE: This applies for non-electrical devices.
				-- Electrical devices can be deleted in schematic only !


			when key_noun_outline =>
				set_noun (NOUN_OUTLINE);
				set_status (et_canvas_board_outline.status_delete_object);


			when key_noun_via =>
				set_noun (NOUN_VIA);
				set_status (et_canvas_board_vias.status_delete_via);


			when key_noun_conductors =>
				set_noun (NOUN_CONDUCTORS);
				set_status (et_canvas_board_conductors.status_delete_object);

			-- when key_noun_track =>
			--	noun := NOUN_TRACK;
			--	set_status (et_canvas_board_tracks.status_delete_object);


			when key_noun_freetrack =>
				set_noun (NOUN_FREETRACK);
				set_status (et_canvas_board_conductors.status_delete_object);



			-- If "m" pressed, then a mode is being selected.
			when key_mode =>
				case noun is
					when NOUN_TRACK | NOUN_CONDUCTORS =>
						next_ripup_mode;
						set_status (to_string (ripup_mode));

					when others => null;
				end case;



			-- If space pressed then the operator wishes to
			-- operate by keyboard:
			when key_space =>
				case noun is
					when NOUN_CONDUCTORS =>
						et_canvas_board_conductors.delete_object (point);

					when NOUN_DEVICE =>
						et_canvas_board_devices.delete_object (point);

						-- when NOUN_TRACK =>
					--	et_canvas_board_tracks.ripup (point);

					when NOUN_FREETRACK =>
						et_canvas_board_conductors.delete_object (point);

					when NOUN_OUTLINE =>
						et_canvas_board_outline.delete_object (point);

					when NOUN_ASSY =>
						et_canvas_board_assy_doc.delete_object (point);

					when NOUN_SILKSCREEN =>
						et_canvas_board_silkscreen.delete_object (point);

					when NOUN_STOPMASK =>
						et_canvas_board_stopmask.delete_object (point);

					when NOUN_STENCIL =>
						et_canvas_board_stencil.delete_object (point);

					when NOUN_KEEPOUT =>
						et_canvas_board_keepout.delete_object (point);
--
--					when NOUN_VIA =>
--						delete_via (KEYBOARD, point);

					when others => null;
				end case;


			-- If page down pressed, then
			-- the operator is clarifying:
			when key_clarify =>
				case noun is
					when NOUN_ASSY =>
						if clarification_pending then
							et_canvas_board_assy_doc.clarify_object;
						end if;

					when NOUN_DEVICE =>
						if clarification_pending then
							et_canvas_board_devices.clarify_object;
						end if;

					when NOUN_SILKSCREEN =>
						if clarification_pending then
							et_canvas_board_silkscreen.clarify_object;
						end if;

					when NOUN_STOPMASK =>
						if clarification_pending then
							et_canvas_board_stopmask.clarify_object;
						end if;

					when NOUN_STENCIL =>
						if clarification_pending then
							et_canvas_board_stencil.clarify_object;
						end if;

					when NOUN_KEEPOUT =>
						if clarification_pending then
							et_canvas_board_keepout.clarify_object;
						end if;

--
--					when NOUN_VIA =>
--						if clarification_pending then
--							select_via;
--						end if;

					when NOUN_OUTLINE =>
						if clarification_pending then
							et_canvas_board_outline.clarify_object;
						end if;

					when NOUN_CONDUCTORS =>
						if clarification_pending then
							et_canvas_board_conductors.clarify_object;
						end if;

					-- when NOUN_TRACK =>
					--	if clarification_pending then
					--		et_canvas_board_tracks.select_track;
					--	end if;

					when NOUN_FREETRACK =>
						if clarification_pending then
							et_canvas_board_conductors.clarify_object;
						end if;


					when others => null;
				end case;


			when others => status_noun_invalid;
		end case;
	end delete;





	procedure fill is
		use et_board_ops_fill_zones;
	begin
		case key is
			when key_noun_zone =>
				set_noun (NOUN_ZONE);
				fill_zones (active_module, log_threshold + 1);

				set_status ("conductor zones filled");

			when others => status_noun_invalid;
		end case;
	end fill;





	procedure flip is
		use et_canvas_board_devices;
	begin
		case key is
			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (status_flip_device);


			-- If space pressed then the operator wishes to operate by keyboard:
			when key_space =>
				case noun is
					when NOUN_DEVICE =>
						et_canvas_board_devices.flip_object (point);

					when others => null;
				end case;


			-- If page down pressed, then the operator is clarifying:
			when key_clarify =>
				case noun is
					when NOUN_DEVICE =>
						if clarification_pending then
							et_canvas_board_devices.clarify_object;
						end if;


					when others => null;
				end case;

			when others => status_noun_invalid;
		end case;
	end flip;





	procedure move is begin
		case key is
			when key_noun_group =>
				set_noun (NOUN_GROUP);
				set_status (et_canvas_board_group.status_move_group);

				-- When dragging groups, we enforce the default grid
				-- and snap the cursor position to the default grid:
				reset_grid_and_cursor;

			when key_noun_assy =>
				set_noun (NOUN_ASSY);
				set_status (et_canvas_board_assy_doc.status_move_object);

			when key_noun_silkscreen =>
				set_noun (NOUN_SILKSCREEN);
				set_status (et_canvas_board_silkscreen.status_move_object);

			when key_noun_stopmask =>
				set_noun (NOUN_STOPMASK);
				set_status (et_canvas_board_stopmask.status_move_object);

			when key_noun_stencil =>
				set_noun (NOUN_STENCIL);
				set_status (et_canvas_board_stencil.status_move_object);

			when key_noun_keepout =>
				set_noun (NOUN_KEEPOUT);
				set_status (et_canvas_board_keepout.status_move_object);

			-- when key_noun_track =>
			--	noun := NOUN_TRACK;
			--	set_status (et_canvas_board_tracks.status_move_track);

			when key_noun_conductors =>
				set_noun (NOUN_CONDUCTORS);
				set_status (et_canvas_board_conductors.status_move_object);

			when key_noun_freetrack =>
				set_noun (NOUN_FREETRACK);
				set_status (et_canvas_board_conductors.status_move_object);

			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (et_canvas_board_devices.status_move_device);

			when key_noun_netchanger =>
				set_noun (NOUN_NETCHANGER);
				set_status (et_canvas_board_netchangers.status_move_netchanger);

			when key_noun_outline =>
				set_noun (NOUN_OUTLINE);
				set_status (et_canvas_board_outline.status_move_object);

			when key_noun_placeholder =>
				set_noun (NOUN_PLACEHOLDER);
				set_status (et_canvas_board_devices.status_move_placeholder);

			when key_noun_via =>
				set_noun (NOUN_VIA);
				set_status (et_canvas_board_vias.status_move_via);

			-- when key_noun_text =>
			--	noun := NOUN_TEXT;
			--	set_status (et_canvas_board_texts.status_move_text);



			-- If space pressed then the operator wishes to operate by keyboard:
			when key_space =>
				case noun is
					when NOUN_GROUP =>
						-- When moving a group, we enforce the default grid
						-- and snap the cursor position to the default grid:
						reset_grid_and_cursor;
						et_canvas_board_group.move_group (
							KEYBOARD, get_cursor_position);

					when NOUN_ASSY =>
						et_canvas_board_assy_doc.move_object (KEYBOARD, point);

					when NOUN_SILKSCREEN =>
						et_canvas_board_silkscreen.move_object (KEYBOARD, point);

					when NOUN_STOPMASK =>
						et_canvas_board_stopmask.move_object (KEYBOARD, point);

					when NOUN_STENCIL =>
						et_canvas_board_stencil.move_object (KEYBOARD, point);

					when NOUN_KEEPOUT =>
						et_canvas_board_keepout.move_object (KEYBOARD, point);

					when NOUN_CONDUCTORS =>
						et_canvas_board_conductors.move_object (KEYBOARD, point);

					-- when NOUN_TRACK =>
					--	et_canvas_board_tracks.move_track (KEYBOARD, point);

					when NOUN_FREETRACK =>
						et_canvas_board_conductors.move_object (KEYBOARD, point);

					when NOUN_DEVICE =>
						et_canvas_board_devices.move_object (KEYBOARD, point);

					when NOUN_NETCHANGER =>
						et_canvas_board_netchangers.move_object (KEYBOARD, point);

					when NOUN_OUTLINE =>
						et_canvas_board_outline.move_object (KEYBOARD, point);

					when NOUN_PLACEHOLDER =>
						et_canvas_board_devices.move_object (KEYBOARD, point);

					-- when NOUN_TEXT =>
					--	et_canvas_board_texts.move_text (KEYBOARD, point);

					when NOUN_VIA =>
						et_canvas_board_vias.move_object (KEYBOARD, point);

					when others => null;
				end case;


			-- If page down pressed, then the operator is clarifying:
			when key_clarify =>
				case noun is
					-- when NOUN_NAME =>
					--	if clarification_pending then
					--		et_canvas_board_devices.clarify_placeholder;
					--	end if;
     --
					-- when NOUN_PURPOSE =>
					--	if clarification_pending then
					--		clarify_placeholder;
					--	end if;

					when NOUN_ASSY =>
						if clarification_pending then
							et_canvas_board_assy_doc.clarify_object;
						end if;

					when NOUN_SILKSCREEN =>
						if clarification_pending then
							et_canvas_board_silkscreen.clarify_object;
						end if;

					when NOUN_STOPMASK =>
						if clarification_pending then
							et_canvas_board_stopmask.clarify_object;
						end if;

					when NOUN_STENCIL =>
						if clarification_pending then
							et_canvas_board_stencil.clarify_object;
						end if;

					when NOUN_KEEPOUT =>
						if clarification_pending then
							et_canvas_board_keepout.clarify_object;
						end if;

					when NOUN_CONDUCTORS =>
						if clarification_pending then
							et_canvas_board_conductors.clarify_object;
						end if;

					-- when NOUN_TRACK =>
					--	if clarification_pending then
					--		et_canvas_board_tracks.select_track;
					--	end if;

					when NOUN_FREETRACK =>
						if clarification_pending then
							et_canvas_board_conductors.clarify_object;
						end if;

					when NOUN_DEVICE | NOUN_PLACEHOLDER =>
						if clarification_pending then
							et_canvas_board_devices.clarify_object;
						end if;

					when NOUN_NETCHANGER =>
						if clarification_pending then
							et_canvas_board_netchangers.clarify_object;
						end if;

					when NOUN_OUTLINE =>
						if clarification_pending then
							et_canvas_board_outline.clarify_object;
						end if;

					-- when NOUN_TEXT =>
					--	if clarification_pending then
					--		et_canvas_board_texts.select_text;
					--	end if;

					when NOUN_VIA =>
						if clarification_pending then
							et_canvas_board_vias.clarify_object;
						end if;

					-- when NOUN_VALUE =>
					--	if clarification_pending then
					--		clarify_placeholder;
					--	end if;

					when others => null;
				end case;

			when others => status_noun_invalid;
		end case;
	end move;





	procedure draw is
		use pac_path_and_bend;
		use et_canvas_board_lines;
	begin
		case key is
			when key_noun_line =>
				set_noun (NOUN_LINE);
				show_line_properties;
				set_status (status_draw_line);


			when key_noun_arc =>
				set_noun (NOUN_ARC);
				-- CS show_arc_properties;
				-- CS set_status (status_draw_arc);


			-- If space pressed, then the operator wishes to operate via keyboard:
			when key_space =>
				case noun is
					when NOUN_LINE =>
						make_path (KEYBOARD, point,
							et_canvas_board_lines.add_by_category'access);

					when others => null;
				end case;

			-- If B pressed, then a bend style is being selected.
			-- this affects only certain modes and is ignored otherwise:
			when key_bend_style =>
				case noun is
					when NOUN_LINE =>
						next_bend_style (live_path);

					when NOUN_ZONE =>
						next_bend_style (live_path); -- CS remove ?

					when others => null;
				end case;

			when others => status_noun_invalid;
		end case;
	end draw;





	procedure paste is begin
		case key is
			-- EVALUATE KEY FOR NOUN:
			when key_noun_group =>
				set_noun (NOUN_GROUP);

				set_status (et_canvas_board_group.status_paste_group);

				-- When copying groups, we enforce the default grid
				-- and snap the cursor position to the default grid:
				reset_grid_and_cursor;

				-- For the subprograms that draw objects
				-- of a group being pasted:
				set_group_being_pasted;


			-- If space pressed, then the operator wishes to operate via keyboard:
			when key_space =>
				case noun is
					when NOUN_GROUP =>
						-- When copying a group, we enforce the default grid
						-- and snap the cursor position to the default grid:
						reset_grid_and_cursor;

						-- Paste the group with its reference point
						-- at the cursor position:
						et_canvas_board_group.paste_group (
							get_cursor_position);


					when others => null;
				end case;

			when others => null;
		end case;
	end paste;





	procedure place is
		use et_canvas_board_texts;
		use et_canvas_board_vias;
	begin
		case key is
			when key_noun_text =>
				set_noun (NOUN_TEXT);
				show_text_properties;
				set_status (status_place_text);


			when key_noun_via =>
				set_noun (NOUN_VIA);
				show_via_properties;


			-- If space pressed, then the operator wishes to operate via keyboard:
			when key_space =>
				case noun is
					when NOUN_TEXT =>
						place_text (point);

					when NOUN_VIA =>
						place_via (point);

					when others => null;
				end case;

			when others => status_noun_invalid;
		end case;
	end place;





	procedure rename is begin
		case key is
			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (et_canvas_board_devices.status_rename_device);

			-- If space pressed then the operator wishes to operate
			-- by keyboard:
			when key_space =>
				case noun is
					when NOUN_DEVICE =>
						et_canvas_board_devices.rename_object (get_cursor_position);

					when others => null;
				end case;


			-- If page down pressed, then the operator is clarifying:
			when key_clarify =>
				case noun is
					when NOUN_DEVICE =>
						if clarification_pending then
							et_canvas_board_devices.clarify_object;
						end if;

					when others => null;
				end case;


			when others => status_noun_invalid;
		end case;
	end rename;





	procedure rotate is begin
		case key is
			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (et_canvas_board_devices.status_rotate_device);


			when key_noun_placeholder =>
				set_noun (NOUN_PLACEHOLDER);
				set_status (et_canvas_board_devices.status_rotate_placeholder);


			-- If space pressed then the operator wishes to operate
			-- by keyboard:
			when key_space =>
				case noun is
					when NOUN_DEVICE | NOUN_PLACEHOLDER =>
						et_canvas_board_devices.rotate_object (get_cursor_position);

					when others => null;
				end case;


			-- If page down pressed, then the operator is clarifying:
			when key_clarify =>
				case noun is
					when NOUN_DEVICE | NOUN_PLACEHOLDER =>
						if clarification_pending then
							et_canvas_board_devices.clarify_object;
						end if;

					when others => null;
				end case;


			when others => status_noun_invalid;
		end case;
	end rotate;





	procedure route is
		use pac_path_and_bend;
		use et_canvas_board_tracks;
	begin
		case key is
			when key_noun_net =>
				set_noun (NOUN_NET);

				show_track_properties;
				set_status (status_draw_track);


			-- If space pressed, then the operator wishes to operate via keyboard.
			when key_space =>
				case noun is
					when NOUN_NET =>
						et_canvas_board_tracks.make_path (KEYBOARD, point);

					when others => null;
				end case;


			-- If "m" pressed, then a snap mode is being selected.
			when key_mode =>
				case noun is
					when NOUN_NET =>
						null;
						-- CS next_snap_mode;

					when others => null;
				end case;


			-- If "b" pressed, then a bend style is being selected.
			when key_bend_style =>
				case noun is
					when NOUN_NET =>
						next_bend_style (live_path);

					when others => null;
				end case;


			-- If page down pressed, then the operator is clarifying:
			when key_clarify =>
				case noun is
					when NOUN_NET =>
						if clarification_pending then
							clarify_airwire;
						end if;

					when others => null;
				end case;


			when others => status_noun_invalid;
		end case;
	end route;





	procedure show is begin
		case key is
			-- EVALUATE KEY FOR NOUN:
			when key_noun_device =>
				set_noun (NOUN_DEVICE);
				set_status (et_canvas_board_devices.status_show_device);

			when key_noun_net =>
				set_noun (NOUN_NET);
				set_status (et_canvas_board_tracks.status_show_net);

			when key_noun_netchanger =>
				set_noun (NOUN_NETCHANGER);
				set_status (et_canvas_board_netchangers.status_show_netchanger);


			-- If space pressed, then the operator wishes to operate via keyboard:
			when key_space =>
				case noun is
					when NOUN_DEVICE =>
						et_canvas_board_devices.show_object (get_cursor_position);


					when NOUN_NET =>
						-- et_canvas_schematic_nets.show_object (get_cursor_position);
						null;

					when NOUN_NETCHANGER =>
						et_canvas_board_netchangers.show_object (get_cursor_position);

					when others => null;
				end case;


			-- If page down pressed, then the operator is clarifying:
			when key_clarify =>
				case noun is
					when NOUN_DEVICE =>
						if clarification_pending then
							et_canvas_board_devices.clarify_object;
						end if;

					when NOUN_NET =>
						if clarification_pending then
							-- et_canvas_schematic_nets.clarify_object;
							null;
						end if;

					when NOUN_NETCHANGER =>
						if clarification_pending then
							et_canvas_board_netchangers.clarify_object;
						end if;


					when others => null;
				end case;

			when others => status_noun_invalid;
		end case;
	end show;





	procedure update is
		use et_board_ops_ratsnest;
	begin
		case key is
			when key_noun_ratsnest =>
				set_noun (NOUN_RATSNEST);
				update_ratsnest (active_module, log_threshold + 1);

				-- CS set_status (status_ratsnest_updated);

			when others => status_noun_invalid;
		end case;
	end update;



begin -- key_pressed

	log (text => "key_pressed (board): " & to_string (key),
		 level => log_threshold);


	--put_line ("board: evaluating other key ...");
--		put_line (gdk_modifier_type'image (key_ctrl));

	case key is

		when others =>

			-- CS: The following block seems not relevant any more and
			-- thus has been put in comments for the time being:

			-- If the command is waiting for finalization, usually by pressing
			-- the space key, AND the primary tool is the keyboard, then
			-- we call the corresponding subprogram right away here:
--			if finalization_is_pending (cmd) and primary_tool = KEYBOARD then
--				case verb is
--					when VERB_PLACE		=> place;
--					when others			=> null;
--				end case;
--
--			else
			-- Evaluate the verb and noun (as typed on the keyboard):

				case expect_entry is
					when EXP_VERB =>
						--put_line ("VERB entered");

						-- Next we expect an entry to select a noun.
						-- If the verb entry is invalid then expect_entry
						-- will be overwritten by EXP_VERB so that the
						-- operator is required to re-enter a valid verb.
						expect_entry := EXP_NOUN;

						-- As long as no valid noun has been entered
						-- display the default noun:
						set_noun (noun_default);

						case key is
							when key_verb_add =>
								set_verb (VERB_ADD);
								status_enter_noun;

							when key_verb_clear =>
								set_verb (VERB_CLEAR);
								status_enter_noun;

							when key_verb_copy =>
								set_verb (VERB_COPY);
								status_enter_noun;

							when key_verb_define =>
								set_verb (VERB_DEFINE);
								status_enter_noun;

							when key_verb_delete =>
								set_verb (VERB_DELETE);
								status_enter_noun;

							when key_verb_draw =>
								set_verb (VERB_DRAW);
								status_enter_noun;

							when key_verb_fill =>
								set_verb (VERB_FILL);
								status_enter_noun;

							when key_verb_flip =>
								set_verb (VERB_FLIP);
								status_enter_noun;

							when key_verb_move =>
								set_verb (VERB_MOVE);
								status_enter_noun;

							when key_verb_paste =>
								set_verb (VERB_PASTE);
								status_enter_noun;

							when key_verb_place =>
								set_verb (VERB_PLACE);
								status_enter_noun;

							when key_verb_rename =>
								set_verb (VERB_RENAME);
								status_enter_noun;

							when key_verb_rotate =>
								set_verb (VERB_ROTATE);
								status_enter_noun;

							when key_verb_route =>
								set_verb (VERB_ROUTE);
								status_enter_noun;

							when key_verb_show =>
								set_verb (VERB_SHOW);
								status_enter_noun;

							when key_verb_update =>
								set_verb (VERB_UPDATE);
								status_enter_noun;


							when others =>
								--put_line ("other key pressed " & gdk_key_type'image (key));

								-- If invalid verb entered, overwrite expect_entry by EXP_VERB
								-- and show error in status bar:
								expect_entry := EXP_VERB;
								status_verb_invalid;
						end case;

						-- Refresh the noun combo box for the (possibly new) verb.
						-- This must be done explicitly here because update_mode_display
						-- (called further down) only reflects verb/noun in the combo
						-- boxes, it does not repopulate the list of available nouns:
						set_up_noun_combo;

						---- Clean up: ???
						---- Some toolbars or property bars must be removed:
						--et_canvas_board_texts.remove_text_properties; -- after placing text


					when EXP_NOUN =>
						--put_line ("NOUN entered");

						case verb is
							when VERB_ADD		=> add;
							when VERB_CLEAR		=> clear_zones;
							when VERB_COPY		=> copy;
							when VERB_DEFINE	=> define_group;
							when VERB_DELETE	=> delete;
							when VERB_DRAW		=> draw;
							when VERB_FILL		=> fill;
							when VERB_FLIP		=> flip;
							when VERB_MOVE		=> move;
							when VERB_PASTE		=> paste;
							when VERB_PLACE		=> place;
							when VERB_RENAME	=> rename;
							when VERB_ROTATE	=> rotate;
							when VERB_ROUTE		=> route;
							when VERB_SHOW		=> show;
							when VERB_UPDATE	=> update;
							when others => null; -- CS
						end case;

				end case;

			-- end if;
	end case;


	redraw;
	-- CS use redraw_board if only board affected
	-- CS redraw after "enter" pressed


	update_mode_display;

	-- CS
	-- exception when event: others =>
		-- CS set_status (exception_message (event));
		--reset_selections;
		-- redraw;
		-- update_mode_display;

end key_pressed;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
