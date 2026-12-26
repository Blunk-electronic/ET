------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                        BOARD OPERATIONS / VIAS                           --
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

-- with ada.text_io;			use ada.text_io;
with ada.strings;					use ada.strings;

with et_module_names;				use et_module_names;
with et_route;

with et_board_ops_signal_layers;
with et_board_ops_ratsnest;			use et_board_ops_ratsnest;

with et_pcb_signal_layers;			use et_pcb_signal_layers;
with et_via_layers;					use et_via_layers;
with et_module;						use et_module;
with et_keywords;					use et_keywords;

with et_modes.board;
with et_undo_redo;
with et_commit;



package body et_board_ops_vias is

	use pac_nets;
	use et_net_names;



	function get_via_positions (
		net_cursor : in pac_nets.cursor)
		return pac_points.list
	is
		use pac_points;
		result : pac_points.list;

		use pac_vias;
		procedure query_via (v : in pac_vias.cursor) is begin
			append (result, get_place (element (v)));
		end query_via;

	begin
		iterate (element (net_cursor).route.vias, query_via'access);
		return result;
	end get_via_positions;








	procedure move_via (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		coordinates		: in type_coordinates;
		point			: in type_vector_model;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level)
	is
		use et_modes.board;
		use et_undo_redo;
		use et_commit;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			-- Once a via has been found, then
			-- all iterators must stop because we
			-- move only the first via that has been found:
			proceed : boolean := true;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use pac_vias;

				via_cursor : pac_vias.cursor := net.route.vias.first;


				procedure query_via (via : in out type_via) is begin
					if in_catch_zone (via, catch_zone) then

						-- Abort all iterators:
						proceed := false;

						log (text => to_string (via), level => log_threshold + 2);

						case coordinates is
							when ABSOLUTE =>
								set_place (via, point);

							when RELATIVE =>
								move_by (via, point);
						end case;

					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name), level => log_threshold + 1);
				log_indentation_up;

				-- Iterate the vias:
				while has_element (via_cursor) and proceed loop
					net.route.vias.update_element (
						via_cursor, query_via'access);

					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


			net_cursor : pac_nets.cursor := module.nets.first;
		begin
			-- Iterate the nets:
			while has_element (net_cursor) and proceed loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			 & " move via",
			level => log_threshold);

		log_indentation_up;

		if commit_design = DO_COMMIT then
			-- Commit the current state of the design:
			commit (PRE, verb, noun, log_threshold);
		end if;


		generic_modules.update_element (
			module_cursor, query_module'access);


		if commit_design = DO_COMMIT then
			-- Commit the new state of the design:
			commit (POST, verb, noun, log_threshold);
		end if;

		update_ratsnest (module_cursor, log_threshold + 1);

		log_indentation_down;
	end move_via;







	procedure copy_via (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		coordinates		: in type_coordinates;
		point			: in type_vector_model;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level)
	is
		use et_modes.board;
		use et_undo_redo;
		use et_commit;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			-- Once a via has been found, then
			-- all iterators must stop because we
			-- move only the first via that has been found:
			proceed : boolean := true;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use pac_vias;
				via_cursor : pac_vias.cursor := net.route.vias.first;

				-- Queries an original via and tests if the via
				-- is in the given catch zone:
				procedure query_original_via (via : in type_via) is begin
					if in_catch_zone (via, catch_zone) then

						-- Abort all iterators:
						proceed := false;

						log (text => to_string (via), level => log_threshold + 2);
					end if;
				end query_original_via;


				-- Creates and places a copy of the original via
				-- as indicated by via_cursor:
				procedure do_copy is
					via_copy : type_via := element (via_cursor);
				begin
					-- Set the position of the new via:
					case coordinates is
						when ABSOLUTE =>
							set_place (via_copy, point);

						when RELATIVE =>
							move_by (via_copy, point);
					end case;

					log (text => "new via: " & to_string (via_copy),
						level => log_threshold + 2);

					net.route.vias.append (via_copy);
				end do_copy;


			begin
				log (text => "net " & to_string (net_name), level => log_threshold + 1);
				log_indentation_up;

				-- Iterate the vias. Abort the iteration
				-- as soon as a via has been found:
				while has_element (via_cursor) loop
					query_element (via_cursor, query_original_via'access);

					if proceed then
						next (via_cursor);
					else
						exit;
					end if;
				end loop;

				-- If a via has been found, then proceed is
				-- false, then we create a copy of the original via:
				if not proceed then
					do_copy;
				end if;

				log_indentation_down;
			end query_net;


			net_cursor : pac_nets.cursor := module.nets.first;

		begin
			-- Iterate the nets:
			while has_element (net_cursor) and proceed loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			 & " copy via",
			level => log_threshold);

		log_indentation_up;

		if commit_design = DO_COMMIT then
			-- Commit the current state of the design:
			commit (PRE, verb, noun, log_threshold);
		end if;


		generic_modules.update_element (
			module_cursor, query_module'access);


		if commit_design = DO_COMMIT then
			-- Commit the new state of the design:
			commit (POST, verb, noun, log_threshold);
		end if;

		update_ratsnest (module_cursor, log_threshold + 1);

		log_indentation_down;
	end copy_via;







	procedure delete_via (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level)
	is
		use et_modes.board;
		use et_undo_redo;
		use et_commit;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			-- Once a via has been found, then
			-- all iterators must stop because we
			-- delete only the first via that has been found:
			proceed : boolean := true;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use pac_vias;

				via_cursor : pac_vias.cursor := net.route.vias.first;

				-- Test if the via candidate is in the given
				-- catch zone:
				procedure query_via (via : in type_via) is begin
					if in_catch_zone (via, catch_zone) then

						-- Abort all iterators:
						proceed := false;

						log (text => to_string (via),
							level => log_threshold + 2);
					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name),
					level => log_threshold + 1);

				log_indentation_up;

				-- Iterate the vias. Abort the iteration
				-- once a via has been found:
				while has_element (via_cursor) loop
					query_element (via_cursor, query_via'access);

					-- If no via has been found, then
					-- advance to the next via.
					-- Otherwise exit this loop:
					if proceed then
						next (via_cursor);
					else
						exit; -- no more probing required
					end if;
				end loop;

				-- If the iteration through the vias has been
				-- aborted, because a via has been found, then
				-- delete the via:
				if not proceed then
					net.route.vias.delete (via_cursor);
				end if;

				log_indentation_down;
			end query_net;


			net_cursor : pac_nets.cursor := module.nets.first;
		begin
			-- Iterate the nets. Abort the iteration once
			-- a via has been found:
			while has_element (net_cursor) and proceed loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			 & " delete via",
			level => log_threshold);

		log_indentation_up;

		if commit_design = DO_COMMIT then
			-- Commit the current state of the design:
			commit (PRE, verb, noun, log_threshold);
		end if;


		generic_modules.update_element (
			module_cursor, query_module'access);


		if commit_design = DO_COMMIT then
			-- Commit the new state of the design:
			commit (POST, verb, noun, log_threshold);
		end if;

		update_ratsnest (module_cursor, log_threshold + 1);

		log_indentation_down;
	end delete_via;








	procedure propose_vias (
		module_cursor	: in pac_generic_modules.cursor;
		catch_zone		: in type_catch_zone;
		count			: in out natural;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use pac_vias;

				via_cursor : pac_vias.cursor := net.route.vias.first;


				procedure query_via (via : in out type_via) is
				begin
					if in_catch_zone (via, catch_zone) then
						set_proposed (via);
						count := count + 1;
						log (text => to_string (via), level => log_threshold + 2);
					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name), level => log_threshold + 1);
				log_indentation_up;

				-- Iterate the vias:
				while has_element (via_cursor) loop
					net.route.vias.update_element (
						via_cursor, query_via'access);

					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


			net_cursor : pac_nets.cursor := module.nets.first;
		begin
			-- Iterate the nets:
			while net_cursor /= pac_nets.no_element loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "proposing vias in" & to_string (catch_zone),
			 level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end propose_vias;








	procedure reset_status_vias (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use pac_vias;

				via_cursor : pac_vias.cursor := net.route.vias.first;


				procedure query_via (via : in out type_via) is
				begin
					reset_status (via);
				end query_via;


			begin
				log (text => "net " & to_string (net_name), level => log_threshold + 1);
				log_indentation_up;

				-- Iterate the airwires:
				while has_element (via_cursor) loop
					net.route.vias.update_element (via_cursor, query_via'access);
					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


			net_cursor : pac_nets.cursor := module.nets.first;
		begin
			-- Iterate the nets:
			while net_cursor /= pac_nets.no_element loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "reset status of all vias",
			 level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end reset_status_vias;








-- GROUPS:

	procedure group_vias_in_rectangular_area (
		module_cursor	: in pac_generic_modules.cursor;
		area			: in type_area;
		layers			: in pac_signal_layers.set;
		log_threshold	: in type_log_level)
	is


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			net_cursor : pac_nets.cursor := module.nets.first;

			-- The deepest signal layer of the module:
			bottom_layer : constant type_signal_layer :=
				et_board_ops_signal_layers.get_deepest_conductor_layer (
				module_cursor);


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use et_route;
				route : type_net_route renames net.route;

				use pac_vias;
				via_cursor : pac_vias.cursor := route.vias.first;


				procedure query_via (
					via : in out type_via)
				is begin
					log (text => "probe " & to_string (via),
						level => log_threshold + 2);

					log_indentation_up;

					if in_area_and_in_any_layer (
						via, area, layers, bottom_layer) then

						log (text => "select " & to_string (via),
							 level => log_threshold + 2);

						set_selected (via);
					end if;

					log_indentation_down;
				end query_via;


			begin
				log (text => "net " & to_string (net_name),
					 level => log_threshold + 1);

				log_indentation_up;

				while has_element (via_cursor) loop
					route.vias.update_element (via_cursor, query_via'access);
					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


		begin
			while has_element (net_cursor) loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			 & " group vias in rectangular area "
			 & to_string (area)
			 & " signal layer(s) " & to_string (layers),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (module_cursor, query_module'access);

		log_indentation_down;
	end group_vias_in_rectangular_area;








	function get_group_via_positions (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level)
		return pac_points.list
	is
		result : pac_points.list;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in type_generic_module)
		is
			pragma unreferenced (module_name);

			use et_nets;
			use pac_nets;
			net_cursor : pac_nets.cursor := module.nets.first;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in type_net)
			is
				use et_route;
				route : type_net_route renames net.route;

				use pac_vias;
				via_cursor : pac_vias.cursor := route.vias.first;


				procedure query_via (
					via : in type_via)
				is
					position : type_vector_model;
				begin
					if is_selected (via) then
						position := get_place (via);

						log (text => to_string (position),
							level => log_threshold + 2);

						-- Add the via position to the result:
						result.append (position);
					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name),
					 level => log_threshold + 1);

				log_indentation_up;

				-- Iterate through the vias:
				while has_element (via_cursor) loop
					query_element (via_cursor, query_via'access);
					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


		begin
			-- Iterate through the nets:
			while has_element (net_cursor) loop
				query_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			 & " get via positions of group",
			level => log_threshold);

		log_indentation_up;

		query_element (module_cursor, query_module'access);

		log_indentation_down;

		return result;
	end get_group_via_positions;









	procedure delete_vias_in_group (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level)
	is
		-- In the course of this procedure selected
		-- vias are searched for. Once a via
		-- has been found, this flag is set:
		via_found : boolean := false;

		-- Here we store the selected via:
		object_via : type_object_via;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in type_generic_module)
		is
			pragma unreferenced (module_name);

			net_cursor : pac_nets.cursor := module.nets.first;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in type_net)
			is
				use et_route;
				route : type_net_route renames net.route;

				use pac_vias;
				via_cursor : pac_vias.cursor := route.vias.first;


				procedure query_via (
					via : in type_via)
				is begin
					if is_selected (via) then
						object_via := (via_cursor, net_cursor);

						log (text => get_position (via),
							level => log_threshold + 2);

						-- Abort all iterators:
						via_found := true;
					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name),
					 level => log_threshold + 1);

				log_indentation_up;

				while has_element (via_cursor)
				and not via_found loop
					query_element (via_cursor, query_via'access);
					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


		begin
			while has_element (net_cursor)
			and not via_found loop
				query_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			 & " delete vias in group",
			level => log_threshold);

		log_indentation_up;

		-- Search for the first selected via in the group:
		query_element (module_cursor, query_module'access);

		-- If a via has been found, then the flag "via_found"
		-- is set. This starts the following loop where
		-- the affected via will be deleted.

		-- This loop will be executed as long as
		-- selected vias exist:
		while via_found loop
		-- CS: safety measure to avoid forever-loop
		-- CS: log the nunmber of deleted vias

			-- If a selected via has been found, then delete it:
			delete_object (module_cursor, object_via, NO_COMMIT,
				log_threshold + 1);

			-- Restart the search for a selected via:
			via_found := false;
			query_element (module_cursor, query_module'access);
		end loop;

		log_indentation_down;
	end delete_vias_in_group;








	procedure move_selected_vias (
		module_cursor	: in pac_generic_modules.cursor;
		offset			: in type_vector_model; -- x/y
		log_threshold	: in type_log_level)
	is


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			net_cursor : pac_nets.cursor := module.nets.first;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use et_route;
				route : type_net_route renames net.route;

				use pac_vias;
				via_cursor : pac_vias.cursor := route.vias.first;


				procedure query_via (
					via : in out type_via)
				is begin
					if is_selected (via) then

						log (text => get_position (via),
							level => log_threshold + 2);

						move_by (via, offset);
					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name),
					 level => log_threshold + 1);

				log_indentation_up;

				while has_element (via_cursor) loop
					route.vias.update_element (via_cursor, query_via'access);
					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


		begin
			while has_element (net_cursor) loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " move selected vias by "
			& to_string (offset),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (module_cursor, query_module'access);

		log_indentation_down;
	end move_selected_vias;








	procedure set_selected_vias_as_moving (
		module_cursor	: in pac_generic_modules.cursor;
		invert			: in boolean := false;
		log_threshold	: in type_log_level)
	is


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			net_cursor : pac_nets.cursor := module.nets.first;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use et_route;
				route : type_net_route renames net.route;

				use pac_vias;
				via_cursor : pac_vias.cursor := route.vias.first;


				procedure query_via (
					via : in out type_via)
				is begin
					if is_selected (via) then

						log (text => get_position (via),
							level => log_threshold + 2);

						if invert then
							clear_moving (via);
						else
							set_moving (via);
						end if;
					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name),
					 level => log_threshold + 1);

				log_indentation_up;

				while has_element (via_cursor) loop
					route.vias.update_element (via_cursor, query_via'access);
					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


		begin
			while has_element (net_cursor) loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		if not invert then
			log (text => "module " & to_string (module_cursor)
				& " set selected vias as moving",
				level => log_threshold);
		else
			log (text => "module " & to_string (module_cursor)
				& " set selected vias as NOT moving",
				level => log_threshold);
		end if;

		log_indentation_up;

		generic_modules.update_element (module_cursor, query_module'access);

		log_indentation_down;
	end set_selected_vias_as_moving;








	procedure copy_selected_vias (
		module_cursor	: in pac_generic_modules.cursor;
		offset			: in type_vector_model; -- x/y
		log_threshold	: in type_log_level)
	is
		-- In the course of this procedure selected
		-- vias are searched for. Once a via
		-- has been found, this flag is set:
		via_found : boolean := false;

		-- Here we store the selected via:
		object_via : type_object_via;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			net_cursor : pac_nets.cursor := module.nets.first;


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				use et_route;
				route : type_net_route renames net.route;

				use pac_vias;
				via_cursor : pac_vias.cursor := route.vias.first;


				procedure query_via (
					via : in out type_via)
				is begin
					if is_selected (via) then

						log (text => get_position (via),
							level => log_threshold + 2);

						-- We have a selected via.
						-- The search must be aborted by setting
						-- this flag:
						via_found := true;

						-- Deselect the original via.
						-- This has the important effect, that the
						-- same via is not found over and over
						-- again (which would cause a forever-loop):
						clear_selected (via);

						-- Backup the cursor of the net
						-- and the via itself:
						object_via := (via_cursor, net_cursor);
					end if;
				end query_via;


			begin
				log (text => "net " & to_string (net_name),
					 level => log_threshold + 1);

				log_indentation_up;

				while has_element (via_cursor) and not via_found loop
					route.vias.update_element (via_cursor, query_via'access);
					next (via_cursor);
				end loop;

				log_indentation_down;
			end query_net;


		begin
			while has_element (net_cursor) and not via_found loop
				module.nets.update_element (net_cursor, query_net'access);
				next (net_cursor);
			end loop;
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " copy selected vias by offset "
			& to_string (offset),
			level => log_threshold);

		log_indentation_up;

		-- Search for the first selected via in the group.
		-- Each via that has been found, will be deselected:
		generic_modules.update_element (
			module_cursor, query_module'access);

		-- If a via has been found, then the
		-- flag "via_found" is set.
		-- This starts the following loop where
		-- the affected via will be copied.

		-- This loop will be executed as long as selected
		-- viass exist:
		while via_found loop
		-- CS: safety measure to avoid forever-loop
		-- CS: log the number of vias copied

			copy_object (module_cursor, object_via, RELATIVE,
				offset, NO_COMMIT, log_threshold + 1);

			-- Restart the search for a selected via:
			via_found := false;

			generic_modules.update_element (
				module_cursor, query_module'access);
		end loop;


		log_indentation_down;
	end copy_selected_vias;




--------------------------------------------------------------------------------

	function get_net_name (
		via	: in type_object_via)
		return type_net_name
	is begin
		return get_net_name (via.net_cursor);
	end get_net_name;



	function is_empty (
		via : in type_object_via)
		return boolean
	is
		use pac_vias;
	begin
		if not has_element (via.via_cursor)
		and not has_element (via.net_cursor) then
			return true;
		else
			return false;
		end if;
	end is_empty;



	function get_via (
		via	: in type_object_via)
		return type_via
	is begin
		return pac_vias.element (via.via_cursor);
	end get_via;




	function get_net_name (
		object : in pac_objects.cursor)
		return type_net_name
	is
		use pac_objects;
		v : constant type_object_via := element (object);
	begin
		return get_net_name (v.net_cursor);
	end get_net_name;







	function get_count (
		objects : in pac_objects.list)
		return natural
	is (natural (objects.length));







	function get_first_object (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return type_object_via
	is
		result : type_object_via;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in type_generic_module)
		is
			pragma unreferenced (module_name);
			proceed : aliased boolean := true;


			procedure query_net (net_cursor : in pac_nets.cursor) is

				procedure query_vias (
					net_name	: in type_net_name;
					net		: in type_net)
				is
					pragma unreferenced (net_name);

					procedure query_via (v : in pac_vias.cursor) is begin
						case flag is
							when PROPOSED =>
								if is_proposed (v) then
									result.net_cursor := net_cursor;
									result.via_cursor := v;
									proceed := false;  -- no further probing required

									log (text => get_position (v),
										level => log_threshold + 2);
								end if;

							when SELECTED =>
								if is_selected (v) then
									result.net_cursor := net_cursor;
									result.via_cursor := v;
									proceed := false;  -- no further probing required

									log (text => get_position (v),
										level => log_threshold + 2);
								end if;

							when others =>
								null; -- CS
						end case;
					end query_via;


				begin
					iterate (net.route.vias, query_via'access, proceed'access);
				end query_vias;


			begin
				log (text => "net " & to_string (key (net_cursor)), level => log_threshold + 1);
				log_indentation_up;
				query_element (net_cursor, query_vias'access);
				log_indentation_down;
			end query_net;


		begin
			iterate (module.nets, query_net'access, proceed'access);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " looking up the first via / " & to_string (flag),
			level => log_threshold);

		log_indentation_up;

		query_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;

		return result;
	end get_first_object;








	function get_objects (
		module_cursor	: in pac_generic_modules.cursor;
		flag			: in type_flag;
		log_threshold	: in type_log_level)
		return pac_objects.list
	is
		use pac_objects;
		result : pac_objects.list;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in type_generic_module)
		is
			pragma unreferenced (module_name);
			proceed : aliased boolean := true;


			procedure query_net (net_cursor : in pac_nets.cursor) is

				procedure query_vias (
					net_name	: in type_net_name;
					net		: in type_net)
				is
					pragma unreferenced (net_name);

					procedure query_via (v : in pac_vias.cursor) is begin
						case flag is
							when PROPOSED =>
								if is_proposed (v) then
									result.append ((v, net_cursor));

									log (text => get_position (v),
										level => log_threshold + 2);
								end if;

							when SELECTED =>
								if is_selected (v) then
									result.append ((v, net_cursor));

									log (text => get_position (v),
										level => log_threshold + 2);
								end if;

							when others =>
								null; -- CS
						end case;
					end query_via;


				begin
					iterate (net.route.vias, query_via'access, proceed'access);
				end query_vias;


			begin
				log (text => "net " & to_string (key (net_cursor)), level => log_threshold + 1);
				log_indentation_up;
				query_element (net_cursor, query_vias'access);
				log_indentation_down;
			end query_net;


		begin
			iterate (module.nets, query_net'access, proceed'access);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " looking up vias / " & to_string (flag),
			level => log_threshold);

		log_indentation_up;

		query_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;

		return result;
	end get_objects;









	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level)
	is

		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				pragma unreferenced (net_name);
				use pac_vias;

				procedure query_via (v : in out type_via) is
				begin
					modify_status (v, operation);
				end query_via;


			begin
				net.route.vias.update_element (
					object.via_cursor, query_via'access);

			end query_net;



		begin
			update_element (
				container	=> module.nets,
				position	=> object.net_cursor,
				process		=> query_net'access);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " modifying status of via "
			& get_position (object.via_cursor)
			& " / " & to_string (operation),
			level => log_threshold);

		log_indentation_up;

		generic_modules.update_element (
			position	=> module_cursor,
			process		=> query_module'access);

		log_indentation_down;
	end modify_status;








	procedure modify_status (
		module_cursor	: in pac_generic_modules.cursor;
		object_cursor	: in pac_objects.cursor;
		operation		: in type_status_operation;
		log_threshold	: in type_log_level)
	is
		use pac_objects;
		object : constant type_object_via := element (object_cursor);
	begin
		modify_status (module_cursor, object, operation, log_threshold);
	end modify_status;










	procedure place_via (
		module_cursor	: in pac_generic_modules.cursor;
		net_name		: in type_net_name; -- reset_n
		via				: in type_via;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level)
	is
		use et_modes.board;
		use et_undo_redo;
		use et_commit;


		console : constant boolean := false; -- for test and debugging only


		procedure locate_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
			net_cursor : constant pac_nets.cursor := find (module.nets, net_name);

			use et_nets;

			procedure locate_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				pragma unreferenced (net_name);
				use pac_vias;
			begin
				append (
					container	=> net.route.vias,
					new_item	=> via);
			end locate_net;

		begin -- locate_module
			if net_exists (net_cursor) then

				pac_nets.update_element (
					container	=> module.nets,
					position	=> net_cursor,
					process		=> locate_net'access);

			else
				log (SEVERITY_ERROR, "Net " & to_string (net_name) & " not found !");
				raise constraint_error;
			end if;
		end locate_module;


	begin -- place_via
		log (text => "module "
			& to_string (module_cursor)
			& " place via in net " & to_string (net_name)
			& " at " & get_position (via)
			& " drill size " & to_string (get_diameter (via))
			& " cat " & to_string (get_category (via)),
			console => console,
			level => log_threshold);

		case via.category is
			when THROUGH =>
				log (text => keyword_restring_inner & space
					 & to_string (get_restring_inner (via)),
					console => console,
					level => log_threshold);

				log (text => keyword_restring_outer & space
					 & to_string (get_restring_outer (via)),
					console => console,
					level => log_threshold);


			when BLIND_DRILLED_FROM_TOP =>
				log (text => keyword_destination & space
					 & to_string (get_bottom_layer (via)),
					console => console,
					level => log_threshold);

				log (text => keyword_restring_inner & space
					 & to_string (get_restring_inner (via)),
					console => console,
					level => log_threshold);

				log (text => keyword_restring_outer & space
					 & to_string (get_restring_top (via)),
					console => console,
					level => log_threshold);


			when BLIND_DRILLED_FROM_BOTTOM =>
				log (text => keyword_destination & space
					 & to_string (get_top_layer (via)),
					console => console,
					level => log_threshold);

				log (text => keyword_restring_inner & space
					 & to_string (get_restring_inner (via)),
					console => console,
					level => log_threshold);

				log (text => keyword_restring_outer & space
					 & to_string (get_restring_bottom (via)),
					console => console,
					level => log_threshold);


			when BURIED =>
				log (text => keyword_layers & space
					 & to_string (get_buried_layers (via)),
					console => console,
					level => log_threshold);

				log (text => keyword_restring_inner & space
					 & to_string (get_restring_inner (via)),
					console => console,
					level => log_threshold);

		end case;


		log_indentation_up;

		if commit_design = DO_COMMIT then
			-- Commit the current state of the design:
			commit (PRE, verb, noun, log_threshold);
		end if;


		update_element (
			container	=> generic_modules,
			position	=> module_cursor,
			process		=> locate_module'access);


		if commit_design = DO_COMMIT then
			-- Commit the new state of the design:
			commit (POST, verb, noun, log_threshold);
		end if;


		update_ratsnest (module_cursor, log_threshold + 1);

		log_indentation_down;
	end place_via;











	function get_net (
		module_cursor	: in pac_generic_modules.cursor;
		via				: in type_via)
		return type_net_name
	is
		use pac_vias;
		result : type_net_name;

		module : type_generic_module renames element (module_cursor);

		proceed : aliased boolean := true;

		procedure query_net (n : in pac_nets.cursor) is
			net : type_net renames element (n);

			procedure query_via (v : in pac_vias.cursor) is begin
				if element (v) = via then
					proceed := false;
					result := key (n);
				end if;
			end query_via;

		begin
			--put_line ("net " & to_string (key (n)));
			iterate (net.route.vias, query_via'access, proceed'access);
		end query_net;

	begin
		iterate (module.nets, query_net'access, proceed'access);
		return result;
	end get_net;









	procedure copy_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		coordinates		: in type_coordinates;
		destination		: in type_vector_model;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level)
	is
		use et_modes.board;
		use et_undo_redo;
		use et_commit;

		use et_nets;
		use et_nets.pac_nets;

		net_name : constant type_net_name := get_net_name (object);

		-- Get the original via to be copied:
		via_original : type_via := get_via (object);


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);


			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				pragma unreferenced (net_name);
			begin
				case coordinates is
					when RELATIVE =>
						-- Move the original via by the given offset:
						move_by (via_original, destination);

					when ABSOLUTE =>
						-- Move the original via to the given destination:
						move_to (via_original, destination);
				end case;

				-- Add the via to the net:
				net.route.vias.append (via_original);
			end query_net;


		begin
			module.nets.update_element (object.net_cursor, query_net'access);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " net " & to_string (net_name)
			& " copy via " & get_position (via_original),
			level => log_threshold);

		log_indentation_up;

		if commit_design = DO_COMMIT then
			-- Commit the current state of the design:
			commit (PRE, verb, noun, log_threshold);
		end if;


		generic_modules.update_element (module_cursor, query_module'access);


		if commit_design = DO_COMMIT then
			-- Commit the new state of the design:
			commit (POST, verb, noun, log_threshold);
		end if;

		update_ratsnest (module_cursor, log_threshold + 1);

		log_indentation_down;
	end copy_object;








	procedure move_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		coordinates		: in type_coordinates; -- relative/absolute
		destination		: in type_vector_model; -- x/y
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level)
	is
		use et_modes.board;
		use et_undo_redo;
		use et_commit;

		new_position : type_vector_model;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				pragma unreferenced (net_name);

				procedure query_via (v : in out type_via) is begin
					set_place (v, new_position);
				end query_via;

			begin
				net.route.vias.update_element (object.via_cursor, query_via'access);
			end query_net;

		begin
			module.nets.update_element (object.net_cursor, query_net'access);
		end query_module;



	begin
		case coordinates is
			when ABSOLUTE =>
				new_position := destination;

			when RELATIVE =>
				new_position := get_place (object.via_cursor);
				move_by (new_position, destination);
		end case;


		log (text => "module " & to_string (module_cursor)
			& " net " & get_net_name (object.net_cursor)
			& " move via from " & get_position (object.via_cursor)
			& " to " & to_string (new_position),
			level => log_threshold);

		log_indentation_up;

		if commit_design = DO_COMMIT then
			-- Commit the current state of the design:
			commit (PRE, verb, noun, log_threshold);
		end if;


		update_element (
			container	=> generic_modules,
			position	=> module_cursor,
			process		=> query_module'access);


		if commit_design = DO_COMMIT then
			-- Commit the new state of the design:
			commit (POST, verb, noun, log_threshold);
		end if;

		update_ratsnest (module_cursor, log_threshold + 1);

		log_indentation_down;
	end move_object;







	procedure delete_object (
		module_cursor	: in pac_generic_modules.cursor;
		object			: in type_object_via;
		commit_design	: in type_commit_design := DO_COMMIT;
		log_threshold	: in type_log_level)
	is
		use et_modes.board;
		use et_undo_redo;
		use et_commit;


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);

			procedure query_net (
				net_name	: in type_net_name;
				net			: in out type_net)
			is
				pragma unreferenced (net_name);
				c : pac_vias.cursor := object.via_cursor;
			begin
				net.route.vias.delete (c);
			end query_net;

		begin
			module.nets.update_element (object.net_cursor, query_net'access);
		end query_module;


	begin
		log (text => "module " & to_string (module_cursor)
			& " net " & get_net_name (object.net_cursor)
			& " delete via at " & get_position (object.via_cursor),
			level => log_threshold);

		log_indentation_up;

		if commit_design = DO_COMMIT then
			-- Commit the current state of the design:
			commit (PRE, verb, noun, log_threshold);
		end if;


		update_element (
			container	=> generic_modules,
			position	=> module_cursor,
			process		=> query_module'access);


		if commit_design = DO_COMMIT then
			-- Commit the new state of the design:
			commit (POST, verb, noun, log_threshold);
		end if;

		update_ratsnest (module_cursor, log_threshold + 1);

		log_indentation_down;
	end delete_object;



end et_board_ops_vias;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
