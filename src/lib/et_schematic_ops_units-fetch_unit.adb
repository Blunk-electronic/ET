------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--              SCHEMATIC OPERATIONS / FETCHING UNITS                       --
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

-- with ada.text_io;			use ada.text_io;
with et_symbol_library;
with et_device_appearance;
with et_device_placeholders.symbols;
with et_device_model_unit_internal;		use et_device_model_unit_internal;
with et_device_model_unit_external;		use et_device_model_unit_external;
with et_unit_name;						use et_unit_name;
use et_unit_name.pac_unit_name;


separate (et_schematic_ops_units)

procedure fetch_unit (
	module_cursor	: in pac_generic_modules.cursor;
	device_name		: in type_device_name;
	unit_name		: in type_unit_name;
	destination		: in type_schematic_object'class;
	commit_design	: in type_commit_design := DO_COMMIT;
	log_threshold	: in type_log_level)
is
	use et_commit;
	use et_undo_redo;
	use et_modes.schematic;

	device_cursor_sch : pac_devices_electrical.cursor;


	procedure query_module (
		module_name	: in type_module_name;
		module		: in out type_generic_module)
	is
		pragma unreferenced (module_name);
		-- CS:
		-- There is a lot of code almost the same as with
		-- copying and fetching devices and units.
		-- See procedure et_schematic_ops-units-add_device
		-- and et_schematic_ops-units-copy_device.
		-- Move common stuff to a single procedure in et_schematic_ops-units.


		use et_device_appearance;

		-- Query whehter the given unit is available:
		unit_query : constant type_unit_query :=
			get_unit_position (device_cursor_sch, unit_name);

		device_cursor_lib : pac_device_models.cursor;
		unit_cursors : type_device_units;


		use pac_units_external;
		use pac_units_internal;
		use pac_device_models;

		ports : pac_symbol_ports.map; -- the positions of the unit ports



		-- Adds an internal unit to the schematic device:
		procedure add_internal is

			-- The unit to be added is accessed by unit_cursors.int.
			procedure do_it (
				device_name	: in type_device_name;
				device		: in out type_device_electrical)
			is
				pragma unreferenced (device_name);


				procedure add_virtual is
					unit : type_device_unit (APPEARANCE_VIRTUAL);
				begin
					unit.set_place (get_place (destination));
					unit.set_rotation (get_rotation (destination));
					unit.set_sheet (get_sheet (destination));

					add_unit (device, key (unit_cursors.int), unit);
				end add_virtual;


				procedure add_real is
					unit : type_device_unit (APPEARANCE_PCB);

					use et_device_placeholders.symbols;
					placeholders : type_text_placeholders;
				begin
					unit.set_place (get_place (destination));
					unit.set_rotation (get_rotation (destination));
					unit.set_sheet (get_sheet (destination));

					-- Text placeholders in the schematic drawing:
					--
					-- Initially, the text placeholders are copies of
					-- the placeholders as they are defined in the symbol model.
					-- This approach has the following implication:
					-- If the position of a placeholder in the symbol model
					-- is changed AFTER the unit has been added to the drawing,
					-- then it DOES NOT get updated.

					-- Get the default positions and rotations of placeholders
					-- according to the rotation of the unit in the schematic:
					placeholders := get_default_placeholders (
						unit_cursors.int, destination);

					set_placeholders (unit, placeholders);

					add_unit (device, key (unit_cursors.int), unit);
				end add_real;


			begin
				log (text => "fetch internal unit "
					 & to_string (key (unit_cursors.int)),
					 level => log_threshold + 2);

				-- Instantiate a symbol so that a unit comes into life:
				case element (device_cursor_lib).appearance is
					when APPEARANCE_VIRTUAL =>
						add_virtual;

					when APPEARANCE_PCB =>
						add_real;

				end case;
			end do_it;


		begin
			pac_devices_electrical.update_element (
				container	=> module.devices,
				position	=> device_cursor_sch,
				process		=> do_it'access);

			-- Get ports of unit and their positions relative to the
			-- unit origin:
			log_indentation_up;
			log (text => "fetch relative port positions of internal unit "
				 & to_string (key (unit_cursors.int)),
				 level => log_threshold + 1);

			ports := get_ports_from_symbol_model (
				device_cursor	=> device_cursor_sch,
				unit_name		=> key (unit_cursors.int));

			log_indentation_down;
		end add_internal;





		-- Adds an external unit to the schematic device:
		procedure add_external is

			-- The unit to be added is accessed by unit_cursors.ext.
			procedure do_it (
				device_name	: in type_device_name;
				device		: in out type_device_electrical)
			is
				pragma unreferenced (device_name);

				use et_symbol_library;
				use pac_symbol_models;


				procedure add_virtual is
					unit : type_device_unit (APPEARANCE_VIRTUAL);
				begin
					unit.set_place (get_place (destination));
					unit.set_rotation (get_rotation (destination));
					unit.set_sheet (get_sheet (destination));

					add_unit (device, key (unit_cursors.ext), unit);
				end add_virtual;


				procedure add_real is
					unit : type_device_unit (APPEARANCE_PCB);

					use et_device_placeholders.symbols;
					symbol_cursor : pac_symbol_models.cursor;

					placeholders : type_text_placeholders;
				begin
					unit.set_place (get_place (destination));
					unit.set_rotation (get_rotation (destination));
					unit.set_sheet (get_sheet (destination));

					-- Get the cursor to the symbol model:
					symbol_cursor := element (unit_cursors.ext).model_cursor;

					-- CS: The symbol should be there now. Otherwise symbol_cursor would assume no_element
					-- and constraint_error would arise here:

					-- Text placeholders in the schematic drawing:
					--
					-- Initially, the text placeholders are copies of
					-- the placeholders as they are defined in the symbol model.
					-- This approach has the following implication:
					-- If the position of a placeholder in the symbol model
					-- is changed AFTER the unit has been added to the drawing,
					-- then it DOES NOT get updated.

					-- Get the default positions and rotations of placeholders
					-- according to the rotation of the unit in the schematic:
					placeholders := get_default_placeholders (
						symbol_cursor, destination);

					set_placeholders (unit, placeholders);

					add_unit (device, key (unit_cursors.ext), unit);
				end add_real;


			begin
				log (text => "fetch external unit "
					 & to_string (key (unit_cursors.ext)), level => log_threshold + 2);

				-- Instanciate a symbol so that a unit comes into life:
				case element (device_cursor_lib).appearance is
					when APPEARANCE_VIRTUAL =>
						add_virtual;

					when APPEARANCE_PCB =>
						add_real;
				end case;
			end do_it;


		begin
			pac_devices_electrical.update_element (
				container	=> module.devices,
				position	=> device_cursor_sch,
				process		=> do_it'access);

			-- Get ports of unit and their positions relative
			-- to the unit origin:
			log_indentation_up;
			log (text => "fetch relative port positions of external unit "
				 & to_string (key (unit_cursors.ext)),
				 level => log_threshold + 1);

			ports := get_ports_from_symbol_model (
				device_cursor	=> device_cursor_sch,
				unit_name		=> key (unit_cursors.ext));

			log_indentation_down;
		end add_external;




		procedure add_ports_to_nets is begin
			log (text => "insert_ports", level => log_threshold + 1);
			log_indentation_up;

			-- Calculate the absolute positions of the unit ports. Rotate first if required:
			-- log (text => "Calculate absolute port positions ...", level => log_threshold + 1);

			if get_rotation (destination) /= zero_rotation then
				rotate_ports (ports, get_rotation (destination));
			end if;

			move_ports (ports, destination);

			-- Insert the new unit ports in the nets of the module:
			insert_ports (
				module_cursor	=> module_cursor,
				device_name		=> device_name,
				unit_name		=> unit_name,
				ports			=> ports,
				sheet			=> get_sheet (destination),
				log_threshold	=> log_threshold + 2);

			log_indentation_down;
		end add_ports_to_nets;



	begin -- query_module

		-- Test whether desired unit is already used by
		-- the device (in schematic). Abort if unit already deployed:
		if unit_query.exists then
			log (SEVERITY_WARNING, "Unit " & to_string (unit_name)
				& " is already deployed in the schematic at "
				& get_position (unit_query.position));
		else
			-- Locate the device model in the library:
			device_cursor_lib := get_device_model (device_cursor_sch);

			-- Get cursor to the desired unit in device model.
			-- The unit can be internal or external.
			unit_cursors := get_unit (device_cursor_lib, unit_name);

			-- If the unit is internal, then add it to the device in the schematic.
			-- If the unit is external, then add external unit to device in schematic:
			if unit_cursors.int /= pac_units_internal.no_element then
				add_internal;
				add_ports_to_nets;

			elsif unit_cursors.ext /= pac_units_external.no_element then
				add_external;
				add_ports_to_nets;
			else
				raise constraint_error; -- CS should never happen.
					-- function any_unit excludes this case.
			end if;
		end if;
	end query_module;



begin
	log (text => "module " & to_string (module_cursor)
		& " device " & to_string (device_name)
		& " fetch unit " & to_string (unit_name) & " and place at "
		& get_position (destination),
		level => log_threshold);

	log_indentation_up;


	if commit_design = DO_COMMIT then
		-- Commit the current state of the design:
		commit (PRE, verb, noun, log_threshold);
	end if;


	-- Locate the targeted device in the given module.
	-- The device must exist. Otherwise an exception will be raised here:
	device_cursor_sch := get_electrical_device (module_cursor, device_name);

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
end fetch_unit;


-- Soli Deo Gloria


-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
