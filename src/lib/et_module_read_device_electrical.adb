------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                    MODULE READ / ELECTRICAL DEVICE                       --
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
-- ToDo:
-- - clean up. rework
--
--
--

-- with ada.text_io;			use ada.text_io;
with ada.directories;

with et_module;						use et_module;

with et_module_names;				use et_module_names;
with et_schematic_geometry;
with et_schematic_coordinates;

with et_keywords;					use et_keywords;
with et_pcb_sides;
with et_board_geometry;
with et_board_coordinates;

with et_device_name;				use et_device_name;

with et_device_model;
with et_device_appearance;
with et_device_purpose;
with et_device_model_names;
with et_device_value;
with et_device_library;				use et_device_library;
with et_device_partcode;
with et_device_properties;			use et_device_properties;
with et_device_read;

with et_device_electrical;			use et_device_electrical;
with et_device_electrical.units;	use et_device_electrical.units;
with et_device_electrical.packge;	use et_device_electrical.packge;
with et_devices_electrical;

with et_device_non_electrical;
with et_devices_non_electrical;

with et_schematic_text;

with et_package_library;
with et_package_name;
with et_package_variant_name;
with et_package_variant;

with et_conventions;

with et_board_ops_signal_layers;		use et_board_ops_signal_layers;

with et_device_placeholders;
with et_device_placeholders.packages;
with et_device_placeholders.symbols;


with et_pcb_stack;

with et_unit_name;
with et_device_unit;
with et_device_units;

with et_mirroring;						use et_mirroring;
with et_alignment;						use et_alignment;
with et_object_status;




package body et_module_read_device_electrical is

	device_name			: et_device_name.type_device_name; -- C12
	device_model_name	: et_device_model_names.type_device_model_name; -- ../libraries/transistor/pnp.dev
	device_model_cursor	: pac_device_models.cursor;
	device_value		: et_device_value.type_device_value; -- 470R
	device_appearance	: et_device_unit.type_appearance_schematic;


	device_partcode	: et_device_partcode.type_device_partcode;
	device_purpose	: et_device_purpose.type_device_purpose;
	device_variant	: et_package_variant_name.type_package_variant_name; -- D, N
	-- CS: use device_properties instead (see below)
	device_properties : type_device_properties; -- CS: no need, remove ?

	-- temporarily collection of units:
	device_units	: et_device_units.pac_units.map; -- PWR, A, B, ...

	device_position	: et_board_coordinates.type_board_object; -- in the layout ! incl. angle and face




	-- These two variables assist when a particular placeholder is appended to the
	-- list of placholders in silk screen, assy doc and their top or bottom face:
	device_text_placeholder_position : et_board_coordinates.type_board_object := et_board_coordinates.placeholder_position_default; -- incl. rotation and face

	device_text_placeholder_layer : et_device_placeholders.packages.type_placeholder_layer :=
	et_device_placeholders.packages.type_placeholder_layer'first; -- silkscreen/assembly_documentation

	-- a single temporarily placeholder of a package
	device_text_placeholder : et_device_placeholders.packages.type_text_placeholder;

	-- the temporarily collection of placeholders of packages (in the layout)
	device_text_placeholders : et_device_placeholders.packages.type_text_placeholders; -- silk screen, assy doc, top, bottom





	device_unit_mirror		: type_mirror := MIRROR_NO;
	device_unit_name		: et_unit_name.type_unit_name; -- GPIO_BANK_1
	-- device_unit_position	: et_schematic_coordinates.type_object_position; -- x,y,sheet,rotation
	device_unit_position	: et_schematic_coordinates.type_schematic_object;

	unit_placeholder_reference	: et_device_placeholders.symbols.type_text_placeholder (meaning => et_device_placeholders.MEANING_NAME);
	-- CS: rename to unit_placeholder_name

	unit_placeholder_value		: et_device_placeholders.symbols.type_text_placeholder (meaning => et_device_placeholders.MEANING_VALUE);
	unit_placeholder_purpose	: et_device_placeholders.symbols.type_text_placeholder (meaning => et_device_placeholders.MEANING_PURPOSE);




	-- temporarily placeholders of unit name (IC12), value (7400) and purpose (clock buffer)
	unit_placeholder			: et_schematic_text.type_text_basic;
	unit_placeholder_position	: et_schematic_geometry.pac_geometry_2.type_vector_model;
	unit_placeholder_meaning	: et_device_placeholders.type_placeholder_meaning := et_device_placeholders.placeholder_meaning_default;



	procedure read_device_electrical (
		line : in type_fields_of_line)
	is
		use et_device_purpose;
		use et_device_model_names;
		use et_device_electrical;
		use et_device_appearance;
		use et_device_value;
		use et_device_partcode;
		use et_package_variant_name;

		kw : constant string := f (line, 1);
	begin
		-- CS: In the following: set a corresponding parameter-found-flag
		if kw = keyword_name then -- name C12
			expect_field_count (line, 2);
			device_name := to_device_name (f (line, 2));

		-- As soon as the appearance becomes clear, a temporarily device is
		-- created where pointer "device" is pointing at:
		elsif kw = keyword_appearance then -- sch_pcb, sch
			expect_field_count (line, 2);
			device_appearance := to_appearance (f (line, 2));

			-- case device_appearance is
			-- 	when APPEARANCE_VIRTUAL =>
			-- 		device := new type_device_electrical'(
			-- 			appearance	=> APPEARANCE_VIRTUAL,
			-- 			others		=> <>);

			-- 	when APPEARANCE_PCB =>
			-- 		device := new type_device_electrical'(
			-- 			appearance	=> APPEARANCE_PCB,
			-- 			others		=> <>);
			-- end case;

		elsif kw = keyword_value then -- value 100n
			expect_field_count (line, 2);

			-- validate value
			device_value := to_value_with_check (f (line, 2));

		elsif kw = keyword_model then -- model passive/capacitors/capacitor.dev
			expect_field_count (line, 2);

			-- Read the relative path to the device model:
			device_model_name := to_file_name (f (line, 2));

		elsif kw = keyword_variant then -- variant S_0805, N, D
			expect_field_count (line, 2);
			check_variant_name_length (f (line, 2));
			device_variant := to_variant_name (f (line, 2));

		elsif kw = keyword_partcode then -- partcode LED_PAC_S_0805_VAL_red
			expect_field_count (line, 2);

			-- validate partcode
			device_partcode := to_partcode (f (line, 2));

		elsif kw = keyword_purpose then -- purpose power_out
			expect_field_count (line, 2);

			-- validate purpose
			device_purpose := to_purpose (f (line, 2));
		else
			invalid_keyword (kw);
		end if;
	end read_device_electrical;






	procedure insert_device_electrical (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level)
	is


		procedure query_module (
			module_name	: in type_module_name;
			module		: in out type_generic_module)
		is
			pragma unreferenced (module_name);
			use et_devices_electrical;
			use et_device_model;
			use et_device_model_names;
			use et_package_name;
			use et_package_variant;



			procedure read_device_model is
				use et_pcb_stack;
				use et_device_read;
			begin
				log (text => "read device model", level => log_threshold + 2);
				log_indentation_up;

				-- Read the device model (like ../libraries/transistor/pnp.dev) and
				-- check the conductor layers:
				read_device (
					file_name		=> device_model_name,
					check_layers	=> (
						check			=> YES,
						deepest_layer	=> get_deepest_conductor_layer (module_cursor)),
					log_threshold	=> log_threshold + 3);

				log_indentation_down;
			end read_device_model;



			use et_device_appearance;
			use et_device_purpose;
			use et_device_value;
			use et_device_partcode;


			procedure validate_prefix is
				use et_conventions;
			begin
				log (text => "validate prefix", level => log_threshold + 2);
				log_indentation_up;

				if not prefix_valid (device_name) then
					--log (message_warning & "prefix of device " & et_libraries.to_string (device_name)
					--	 & " not conformant with conventions !");
					null; -- CS output something helpful
				end if;

				log_indentation_down;
			end validate_prefix;



			-- Checks for invalid characters in the properties of the
			-- device if it is real.
			-- Assigns appearance specific variables if the device is real.
			-- Otherwise nothing happens here:
			procedure check_characters is
				use et_package_variant_name;
			begin
				if device_appearance = APPEARANCE_PCB then
					log (text => "check characters", level => log_threshold + 2);
					log_indentation_up;


					-- value:
					if not value_characters_valid (device_value) then
						log (SEVERITY_WARNING, "value of " & to_string (device_name) &
								" contains invalid characters !");
						log_indentation_reset; -- CS no need ?
						value_invalid (to_string (device_value));
					end if;

					log (text => "value " & to_string (device_value), level => log_threshold + 2);

					if not et_conventions.value_valid (device_value, get_prefix (device_name)) then
						log (SEVERITY_WARNING, "value of " & to_string (device_name) &
							" not conformant with conventions !");
					end if;


					-- partcode:
					log (text => "partcode " & to_string (device_partcode), level => log_threshold + 2);
					if partcode_characters_valid (device_partcode) then
						null;
					else
						log_indentation_reset; -- CS no need ?
						partcode_invalid (to_string (device_partcode));
					end if;


					-- purpose:
					log (text => "purpose " & to_string (device_purpose), level => log_threshold + 2);
					if purpose_characters_valid (device_purpose) then
						null;
					else
						log_indentation_reset; -- CS no need ?
						purpose_invalid (to_string (device_purpose));
					end if;


					-- variant:
					log (text => "variant " & to_string (device_variant), level => log_threshold + 2);
					check_variant_name_characters (device_variant);

					-- CS: warn operator if provided but ignored due to the fact that device is virtual

					log_indentation_down;
				end if;
			end check_characters;


			inserted : boolean;

			-- Adds the device to the schematic:
			procedure add_device_to_schematic is
				device_cursor : pac_devices_electrical.cursor;
				device : type_device_electrical (device_appearance);

				use et_board_coordinates;
			begin
				log (text => "add device to schematic", level => log_threshold + 2);
				log_indentation_up;

				set_device_model (device, device_model_cursor);
				set_units (device, device_units);

				if device_appearance = APPEARANCE_PCB then
					set_variant (device, device_variant);

					set_place (device, get_place (device_position));
					set_rotation (device, get_rotation (device_position));
					set_face (device, get_face (device_position));

					set_placeholders (device, device_text_placeholders);

					set_value (device, device_value);
					set_partcode (device, device_partcode);
					set_purpose (device, device_purpose);
				end if;

				pac_devices_electrical.insert (
					container	=> module.devices,
					position	=> device_cursor,
					inserted	=> inserted,
					key			=> device_name, -- IC23, R5, LED12
					new_item	=> device);

				log_indentation_down;
			end add_device_to_schematic;


			-- Tests the "inserted" flag and issues a log message.
			-- The inserted-flag indicates that the device does not exist
			-- already:
			procedure check_for_name_in_use is begin
				log (text => "check for name in use", level => log_threshold + 2);
				log_indentation_up;

				-- The device name must not be in use by any electrical device:
				if not inserted then
					et_device_electrical.device_name_in_use (device_name);
				end if;

				-- The device name must not be in use by any non-electrical device:
				if module.devices_non_electric.contains (device_name) then
					et_device_non_electrical.device_name_in_use (device_name);
				end if;

				log_indentation_down;
			end check_for_name_in_use;



			-- Derives the package name from the model and package
			-- variant. Checks if variant exits in device model.
			function get_package_name
				return type_package_name
			is
				use et_package_variant_name;
				name : type_package_name; -- S_SO14 -- to be returned


				procedure query_variants (
					model	: in type_device_model_name; -- libraries/devices/7400.dev
					dev_lib	: in type_device_model) -- a device in the library
				is
					use et_package_library;
					use pac_package_variants;
					variant_cursor : pac_package_variants.cursor;
					use ada.directories;
				begin
					-- Locate the variant (specified by the device in the module) in
					-- the device model.
					variant_cursor := pac_package_variants.find (
						container	=> dev_lib.variants,
						key			=> device_variant); -- the variant name from the module !

					-- The variant should be there. Otherwise abort.
					if variant_cursor = pac_package_variants.no_element then
						log (SEVERITY_ERROR, "variant " & to_string (device_variant) &
							" not available in device model " & to_string (model) & " !");
						raise constraint_error;
					else
						name := to_package_name (base_name (
							get_package_model_name (element (variant_cursor).model_cursor)));
					end if;
				end query_variants;


			begin
				log_indentation_up;

				log (text => "verify package variant " & to_string (device_variant)
					 & " in device model " & get_device_model_name (device_model_cursor),
					 level => log_threshold + 2);

				-- Query package variants
				pac_device_models.query_element (
					position	=> device_model_cursor,
					process		=> query_variants'access);

				log_indentation_down;
				return name;
			end get_package_name;




			procedure validate_partcode is begin
				log (text => "validate partcode", level => log_threshold + 2);
				log_indentation_up;

				-- Validate partcode according to category, package and value:
				if device_appearance = APPEARANCE_PCB then
					et_conventions.validate_partcode (
						partcode		=> device_partcode,
						device_name		=> device_name,

						-- Derive package name from device.model and device.variant.
						-- Check if variant specified in device.model.
						packge			=> get_package_name,

						value			=> device_value,
						log_threshold	=> log_threshold + 3);
				end if;

				log_indentation_down;
			end validate_partcode;



			procedure clean_up is
				use et_package_variant_name;
			begin
				-- clean up temporarily variables for next device
				-- CS ? device_name		:= (others => <>);
				device_position		:= et_board_coordinates.package_position_default;
				device_model_name	:= to_file_name ("");
				device_value		:= type_device_value (pac_device_value.to_bounded_string (""));
				device_purpose		:= type_device_purpose (pac_device_purpose.to_bounded_string (""));
				device_partcode		:= type_device_partcode (pac_device_partcode.to_bounded_string (""));
				device_variant		:= to_variant_name ("");
				device_units.clear;
				device_text_placeholders := (others => <>);
				reset_properties (device_properties);
				-- CS use constant for emtpy variant
				-- Better: Use procedures that reset the variables
				-- to their default values.
			end clean_up;


		begin
			log (text => "device " & to_string (device_name),
				 level => log_threshold + 1);

			log_indentation_up;

			-- The device model must be read first because
			-- later a cursor to the device model is required
			-- to create the link between schematic device and device model:
			read_device_model;

			validate_prefix;

			-- Assign the cursor to the device model;
			device_model_cursor := get_device_model (device_model_name);

			check_characters;

			add_device_to_schematic;

			check_for_name_in_use;

			validate_partcode;

			clean_up;

			log_indentation_down;
		end query_module;



	begin
		log (text => "module " & to_string (module_cursor)
			& " insert device (electrical)", level => log_threshold);

		log_indentation_up;

		update_element (
			container	=> generic_modules,
			position	=> module_cursor,
			process		=> query_module'access);


		log_indentation_down;
	end insert_device_electrical;










	procedure read_package_position (
		line : in type_fields_of_line)
	is
		use et_board_coordinates;
		kw : constant string := f (line, 1);
	begin
		-- CS: In the following: set a corresponding parameter-found-flag
		if kw = keyword_position then -- position x 163.500 y 92.500 rotation 0.00 face top
			expect_field_count (line, 9);

			-- extract package position starting at field 2
			device_position := type_board_object (to_board_object_position (line, 2));

		else
			invalid_keyword (kw);
		end if;
	end read_package_position;






	procedure set_package_position is begin
		-- Assign coordinates of package to temporarily device:
		-- CS: constraint error will arise here if the device is virtual.
		-- issue warning and skip this statement in this case:
		--device.position := device_position;
		null;

		-- reset device package position for next device
		-- device_position := et_board_coordinates.package_position_default;
	end set_package_position;










	procedure read_unit (
		line : in type_fields_of_line)
	is
		use et_schematic_coordinates;
		use et_unit_name;

		kw : constant string := f (line, 1);
	begin
		-- CS: In the following: set a corresponding parameter-found-flag
		if kw = keyword_name then -- name 1, GPIO_BANK_1, ...
			expect_field_count (line, 2);
			device_unit_name := to_unit_name (f (line, 2));

		elsif kw = keyword_position then -- position sheet 1 x 1.000 y 5.555 rotation 180.0
			expect_field_count (line, 9);

			-- extract position of unit starting at field 2
			set_position (device_unit_position, line, 2);

		elsif kw = keyword_mirrored then -- mirrored no/along_x_axis/along_y_axis
			expect_field_count (line, 2);
			device_unit_mirror := to_mirror_style (f (line, 2));

		else
			invalid_keyword (kw);
		end if;
	end read_unit;








	procedure insert_unit (
		module_cursor	: in pac_generic_modules.cursor;
		log_threshold	: in type_log_level)
	is


		procedure insert_unit is
			use et_schematic_coordinates;
			use et_device_unit;
			use et_device_units;
			use et_unit_name;
			use et_device_appearance;
			use et_object_status;
		begin
			log_indentation_up;
			-- log (text => "unit " & to_string (device_unit_name), log_threshold + 1);
			-- No good idea. Confuses operator because units are collected BEFORE the device is complete.

			-- Depending on the appearance of the device, a virtual or real unit
			-- is inserted in the unit list of the device.

			case device_appearance is
				when APPEARANCE_VIRTUAL =>
					pac_units.insert (
						container	=> device_units,
						key			=> device_unit_name,
						new_item	=> to_unit (
							appearance	=> APPEARANCE_VIRTUAL,
							object		=> device_unit_position,
							mirror		=> device_unit_mirror));


				when APPEARANCE_PCB =>
					-- A unit of a real device has placeholders:
					pac_units.insert (
						container	=> device_units,
						key			=> device_unit_name,
						new_item	=> to_unit (
							appearance		=> APPEARANCE_PCB,
							object			=> device_unit_position,
							mirror			=> device_unit_mirror,
							placeholders	=> (
								-- The placeholders for name, value and purpose have
								-- been built and can now be assigned to the unit:
								name		=> unit_placeholder_reference,
								value		=> unit_placeholder_value,
								purpose		=> unit_placeholder_purpose)));
			end case;

			-- clean up for next unit
			reset_position (device_unit_position);

			device_unit_name := unit_name_default;
			--device_unit := (others => <>);
			device_unit_mirror := MIRROR_NO;
			--device_unit_rotation := geometry.zero_rotation;

			-- CS reset placeholders for name, value and purpose ?

			log_indentation_down;
		end insert_unit;


	begin
		log (text => "module " & to_string (module_cursor)
			& " insert unit", level => log_threshold);

		log_indentation_up;

		-- CS
		-- update_element (
		--	container	=> generic_modules,
		--	position	=> module_cursor,
		--	process		=> query_module'access);
		insert_unit;

		log_indentation_down;

	end insert_unit;






	procedure insert_units is begin
		-- insert temporarily collection of units in device
		-- device.units := device_units;
		null;

		-- clear temporarily collection of units for next device
		-- et_device_units.pac_units.clear (device_units);
	end insert_units;









	procedure read_unit_placeholder (
		line : in type_fields_of_line)
	is
		use et_device_placeholders;
		use et_schematic_text;
		use et_schematic_geometry.pac_geometry_2;
		kw : constant string := f (line, 1);
	begin
		-- CS: In the following: set a corresponding parameter-found-flag
		if kw = keyword_meaning then -- meaning reference, value or purpose
			expect_field_count (line, 2);
			unit_placeholder_meaning := to_meaning (f (line, 2));

		elsif kw = keyword_position then -- position x 0.000 y 5.555
			expect_field_count (line, 5);

			-- extract position of placeholder starting at field 2
			unit_placeholder_position := to_vector_model (line, 2);

		elsif kw = keyword_size then -- size 3.0
			expect_field_count (line, 2);
			unit_placeholder.size := to_distance (f (line, 2));

		elsif kw = keyword_rotation then -- rotation 90.0
			expect_field_count (line, 2);

			unit_placeholder.rotation := pac_text_schematic.to_rotation_doc (f (line, 2));

--											elsif kw = keyword_style then -- stlye italic
--												expect_field_count (line, 2);
--
--												unit_placeholder.style := et_symbol_model.to_text_style (f (line, 2));

		elsif kw = keyword_alignment then -- alignment horizontal center vertical center
			expect_field_count (line, 5);

			-- extract alignment of placeholder starting at field 2
			unit_placeholder.alignment := to_alignment (line, 2);

		else
			invalid_keyword (kw);
		end if;
	end read_unit_placeholder;






	procedure build_unit_placeholder is
		use et_device_placeholders;
		use et_schematic_geometry;
	begin
		case unit_placeholder_meaning is
			when MEANING_NAME =>
				unit_placeholder_reference := (unit_placeholder with
					meaning => MEANING_NAME);

				unit_placeholder_reference.set_place (unit_placeholder_position);


			when MEANING_VALUE =>
				unit_placeholder_value := (unit_placeholder with
					meaning => MEANING_VALUE);

				unit_placeholder_value.set_place (unit_placeholder_position);


			when MEANING_PURPOSE =>
				unit_placeholder_purpose := (unit_placeholder with
					meaning => MEANING_PURPOSE);

				unit_placeholder_purpose.set_place (unit_placeholder_position);


			when others =>
				log (SEVERITY_ERROR, "meaning of placeholder not supported !", console => true);
				raise constraint_error;
		end case;

		-- clean up for next placeholder
		unit_placeholder := (others => <>);
		unit_placeholder_meaning := placeholder_meaning_default;
		unit_placeholder_position := pac_geometry_2.origin;

	end build_unit_placeholder;






	procedure read_device_text_placeholder (
		line : in type_fields_of_line)
	is
		use et_device_placeholders;
		use et_device_placeholders.packages;
		use et_board_geometry;
		use et_board_geometry.pac_geometry_2;
		use et_board_coordinates;
		kw : constant string := f (line, 1);
	begin
		-- CS: In the following: set a corresponding parameter-found-flag
		if kw = keyword_meaning then -- meaning name, value, ...
			expect_field_count (line, 2);
			device_text_placeholder.meaning := to_meaning (f (line, 2));

		elsif kw = keyword_layer then -- layer silkscreen/assy_doc
			expect_field_count (line, 2);
			device_text_placeholder_layer := to_placeholder_layer (f (line, 2));

		elsif kw = keyword_anchor then -- anchor relative/absolute
			expect_field_count (line, 2);
			device_text_placeholder.anchor_mode := to_anchor_mode (f (line, 2));

		elsif kw = keyword_position then -- position x 0.000 y 5.555 rotation 0.00 face top
			expect_field_count (line, 9);

			-- extract position of placeholder starting at field 2
			device_text_placeholder_position :=
				type_board_object (to_board_object_position (line, 2));

		elsif kw = keyword_size then -- size 5
			expect_field_count (line, 2);
			device_text_placeholder.size := to_distance (f (line, 2));

		elsif kw = keyword_linewidth then -- linewidth 0.15
			expect_field_count (line, 2);

			device_text_placeholder.line_width := to_distance (f (line, 2));

		elsif kw = keyword_alignment then -- alignment horizontal center vertical center
			expect_field_count (line, 5);

			-- extract alignment of placeholder starting at field 2
			device_text_placeholder.alignment := to_alignment (line, 2);

		else
			invalid_keyword (kw);
		end if;
	end read_device_text_placeholder;






	procedure insert_package_placeholder is
		use et_device_placeholders.packages;
		use et_pcb_sides;
		use et_board_coordinates;
	begin
		-- device_text_placeholder.position := et_board_geometry.pac_geometry_2.type_position (device_text_placeholder_position);
		set_place (device_text_placeholder, get_place (device_text_placeholder_position));
		set_rotation (device_text_placeholder, get_rotation (device_text_placeholder_position));

		case device_text_placeholder_layer is
			when SILKSCREEN =>
				case get_face (device_text_placeholder_position) is

					when TOP =>
						pac_text_placeholders.append (
							container	=> device_text_placeholders.silkscreen.top,
							new_item	=> device_text_placeholder);

					when BOTTOM =>
						pac_text_placeholders.append (
							container	=> device_text_placeholders.silkscreen.bottom,
							new_item	=> device_text_placeholder);
				end case;

			when ASSY_DOC =>
				case get_face (device_text_placeholder_position) is

					when TOP =>
						pac_text_placeholders.append (
							container	=> device_text_placeholders.assy_doc.top,
							new_item	=> device_text_placeholder);

					when BOTTOM =>
						pac_text_placeholders.append (
							container	=> device_text_placeholders.assy_doc.bottom,
							new_item	=> device_text_placeholder);
				end case;

		end case;

		-- reset placeholder for next placeholder
		reset_placeholder (device_text_placeholder);
		device_text_placeholder_position := placeholder_position_default;

	end insert_package_placeholder;





	procedure insert_placeholders is begin
		-- Insert placeholder collection in temporarily device:
		-- CS: constraint error will arise here if the device is virtual.
		-- issue warning and skip this statement in this case:
		-- device.placeholders := device_text_placeholders;
		null;

		-- clean up for next collection of placeholders
		-- CS ?
		-- device_text_placeholders := (others => <>);
	end insert_placeholders;



end et_module_read_device_electrical;


-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
