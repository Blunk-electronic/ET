------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                             DEVICE UNIT                                  --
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
-- <http://www.gnu.org/licenses/>.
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
with et_exceptions;						use et_exceptions;


package body et_device_unit is



	function is_real (
		unit : in type_device_unit)
		return boolean
	is (unit.appearance = APPEARANCE_PCB);



	function to_unit (
		appearance		: in type_appearance_schematic;
		object			: in type_schematic_object'class;
		mirror			: in type_mirror := MIRROR_NO;
		placeholders	: in type_text_placeholders := default_text_placeholders)
		return type_device_unit
	is
		unit : type_device_unit (appearance => appearance);
	begin
		case unit.appearance is
			when APPEARANCE_VIRTUAL =>
				unit := (type_schematic_object (object)
					with APPEARANCE_VIRTUAL, mirror);

			when APPEARANCE_PCB =>
				unit := (type_schematic_object (object)
					with APPEARANCE_PCB, mirror, placeholders);

		end case;

		return unit;
	end to_unit;




	function get_position (
		unit	: in type_device_unit)
		return type_schematic_object
	is (type_schematic_object (unit));






-- MIRROR STATUS:

	function get_mirror_status (
		unit	: in type_device_unit)
		return type_mirror
	is (unit.mirror_status);


	function get_mirror_status (
		unit	: in type_device_unit)
		return string
	is (to_string (unit.mirror_status));


	procedure set_mirror_status (
		unit	: in out type_device_unit;
		mirror	: in type_mirror)
	is begin
		unit.mirror_status := mirror;
	end set_mirror_status;



	procedure toggle_mirror_status (
		unit	: in out type_device_unit)
	is begin
		toggle_along_y (unit.mirror_status);
	end toggle_mirror_status;







	procedure unit_not_found (
		name : in type_unit_name)
	is begin
		raise semantic_error_1 with
			"ERROR: Unit " & to_string (name) & " not found !";
	end unit_not_found;









-- PLACEHOLDERS:


	function get_placeholders (
		unit : in type_device_unit)
		return type_text_placeholders
	is begin
		if is_real (unit) then
			return unit.placeholders;
		else
			return (others => <>);
		end if;
	end get_placeholders;




	function get_placeholder (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return type_text_placeholder
	is
		p : constant type_text_placeholders := get_placeholders (unit);
	begin
		case meaning is
			when MEANING_NAME =>
				return p.name;

			when MEANING_PURPOSE =>
				return p.purpose;

			when MEANING_VALUE =>
				return p.value;
		end case;
	end get_placeholder;




	function get_placeholder_place (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return type_vector_model
	is
		p : constant type_text_placeholders := get_placeholders (unit);
	begin
		case meaning is
			when MEANING_NAME =>
				return get_place (p.name);

			when MEANING_PURPOSE =>
				return get_place (p.purpose);

			when MEANING_VALUE =>
				return get_place (p.value);
		end case;
	end get_placeholder_place;





	function placeholder_in_catch_zone (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning;
		zone	: in type_catch_zone)
		return boolean
	is
		ph : constant type_text_placeholders := get_placeholders (unit);
		up : constant type_vector_model := get_place (unit);

		result : boolean := false;
	begin
		case meaning is
			when MEANING_NAME =>
				result := in_catch_zone (ph.name, up, zone);

			when MEANING_PURPOSE =>
				result := in_catch_zone (ph.purpose, up, zone);

			when MEANING_VALUE =>
				result := in_catch_zone (ph.value, up, zone);
		end case;

		return result;
	end placeholder_in_catch_zone;




	procedure set_placeholder_status (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning;
		operation	: in type_status_operation)
	is begin
		case meaning is
			when MEANING_NAME =>
				modify_status (unit.placeholders.name, operation);

			when MEANING_VALUE =>
				modify_status (unit.placeholders.value, operation);

			when MEANING_PURPOSE =>
				modify_status (unit.placeholders.purpose, operation);

		end case;
	end set_placeholder_status;




	function is_proposed (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return boolean
	is begin
		case meaning is
			when MEANING_NAME =>
				return is_proposed (unit.placeholders.name);

			when MEANING_VALUE =>
				return is_proposed (unit.placeholders.value);

			when MEANING_PURPOSE =>
				return is_proposed (unit.placeholders.purpose);
		end case;
	end is_proposed;




	function is_selected (
		unit	: in type_device_unit;
		meaning	: in type_placeholder_meaning)
		return boolean
	is begin
		case meaning is
			when MEANING_NAME =>
				return is_selected (unit.placeholders.name);

			when MEANING_VALUE =>
				return is_selected (unit.placeholders.value);

			when MEANING_PURPOSE =>
				return is_selected (unit.placeholders.purpose);
		end case;
	end is_selected;





	procedure set_placeholder_status_proposed (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning)
	is begin
		case meaning is
			when MEANING_NAME =>
				set_proposed (unit.placeholders.name);

			when MEANING_VALUE =>
				set_proposed (unit.placeholders.value);

			when MEANING_PURPOSE =>
				set_proposed (unit.placeholders.purpose);

		end case;
	end set_placeholder_status_proposed;




	procedure reset_placeholders_status (
		unit		: in out type_device_unit)
	is begin
		reset_status (unit.placeholders);
	end reset_placeholders_status;





	procedure set_placeholders (
		unit			: in out type_device_unit;
		placeholders	: in type_text_placeholders)
	is begin
		unit.placeholders := placeholders;
	end set_placeholders;



	procedure move_placeholder (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning;
		coordinates	: in type_coordinates; -- relative/absolute
		point		: in type_vector_model) -- x/y
	is
		-- In case absolute movement is required, calculate the
		-- new position of the placeholder relative to the unit origin:
		pos_abs : constant type_vector_model :=
			get_distance_relative (get_place (unit), point);

	begin
		case meaning is
			when MEANING_NAME =>
				case coordinates is
					when ABSOLUTE =>
						--log (text => "pos " & to_string (point));
						move_to (unit.placeholders.name, pos_abs);

					when RELATIVE =>
						move_by (unit.placeholders.name, point);
				end case;


			when MEANING_VALUE =>
				case coordinates is
					when ABSOLUTE =>
						move_to (unit.placeholders.value, pos_abs);

					when RELATIVE =>
						move_by (unit.placeholders.value, point);
				end case;


			when MEANING_PURPOSE =>
				case coordinates is
					when ABSOLUTE =>
						move_to (unit.placeholders.purpose, pos_abs);

					when RELATIVE =>
						move_by (unit.placeholders.purpose, point);
				end case;

		end case;
	end move_placeholder;








	procedure rotate_placeholder (
		unit		: in out type_device_unit;
		meaning		: in type_placeholder_meaning;
		toggle		: in boolean;
		rotation	: in type_rotation_documentation)
	is begin
		case meaning is
			when MEANING_NAME =>
				if toggle then
					toggle_rotation (unit.placeholders.name);
				else
					unit.placeholders.name.rotation := rotation;
				end if;


			when MEANING_VALUE =>
				if toggle then
					toggle_rotation (unit.placeholders.value);
				else
					unit.placeholders.value.rotation := rotation;
				end if;


			when MEANING_PURPOSE =>
				if toggle then
					toggle_rotation (unit.placeholders.purpose);
				else
					unit.placeholders.purpose.rotation := rotation;
				end if;

		end case;
	end rotate_placeholder;





	procedure rotate_placeholders (
		unit		: in out type_device_unit;
		rotation	: in type_rotation_model)
	is begin
		rotate_placeholders (unit.placeholders, rotation);
	end rotate_placeholders;



end et_device_unit;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
