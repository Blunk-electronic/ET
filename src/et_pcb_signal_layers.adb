------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                          PCB / SIGNAL LAYERS                             --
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
with ada.characters.handling;	use ada.characters.handling;
with ada.strings.bounded;		use ada.strings.bounded;

with ada.strings;				use ada.strings;
with ada.strings.fixed;		use ada.strings.fixed;



package body et_pcb_signal_layers is


	function to_string (
		category	: in type_signal_layer_category)
		return string
	is (type_signal_layer_category'image (category));




	function invert_category (cat : in type_signal_layer_category)
		return type_signal_layer_category
	is
		result : type_signal_layer_category := INNER;
	begin
		case cat is
			when OUTER_TOP		=> result := OUTER_BOTTOM;
			when OUTER_BOTTOM	=> result := OUTER_TOP;
			when INNER			=> null; -- assume default
		end case;

		return result;
	end invert_category;




	function to_string (layer : in type_signal_layer)
		return string
	is (trim (type_signal_layer'image (layer), left));



	function to_signal_layer (layer : in string)
		return type_signal_layer
	is (type_signal_layer'value (layer));



	function get_length (
		layers	: in pac_signal_layers.set)
		return natural
	is (natural (layers.length));





	procedure add_signal_layer (
		layers	: in out pac_signal_layers.set;
		layer	: in type_signal_layer)
	is begin
		layers.insert (layer);
	end add_signal_layer;



	procedure add_signal_layer (
		layers	: in out pac_signal_layers.set;
		layer	: in string)
	is
		l : type_signal_layer;
	begin
		l := to_signal_layer (layer);
		layers.insert (l);
	end add_signal_layer;




	procedure delete_signal_layer (
		layers	: in out pac_signal_layers.set;
		layer	: in type_signal_layer)
	is begin
		null; -- CS
	end delete_signal_layer;


	procedure delete_signal_layer (
		layers	: in out pac_signal_layers.set;
		layer	: in string)
	is begin
		null; -- CS
	end delete_signal_layer;





	function to_string (
		layers : in pac_signal_layers.set)
		return string
	is
		-- CS: Currently the range notation like 5-9 is not supported.
		-- The return is 5,6,7,8,9 instead.

		-- The layer numbers will be stored here:
		package pac_layer_string is new generic_bounded_length (100); -- CS increase if necessary.

		type type_layer_string is new pac_layer_string.bounded_string;

		layer_string : type_layer_string; -- to be returned

		-- set a cursor to the last layer in the given layer set:
		last_layer : constant pac_signal_layers.cursor := layers.last;


		procedure query_layer (cursor : in pac_signal_layers.cursor) is begin
		-- Append the layer number to the return string.
			layer_string := layer_string & to_bounded_string (to_string (element (cursor)));

			-- If not the last layer, append a comma:
			if cursor /= last_layer then
				layer_string := layer_string & layer_term_separator;
			end if;
		end query_layer;

	begin -- to_string
		-- the return string always starts with an opening bracket:
		layer_string := layer_string & layer_term_start;

		iterate (layers, query_layer'access);

--		for l in type_signal_layer'first .. type_signal_layer'last loop
--			null;
--		end loop;

		-- the return string always ends with a closing bracket:
		layer_string := layer_string & layer_term_end;

		return to_string (layer_string);
	end to_string;









	function to_signal_layers (
		layers			: in string; -- 2 or [1,3,5-9]
		log_threshold	: in type_log_level;
		error			: out boolean)
		return pac_signal_layers.set
	is
		-- CS: clean up, rework

		layer_set : pac_signal_layers.set; -- to be returned
		char : character;

		package number_string is new generic_bounded_length (3);
		use number_string;
		number : number_string.bounded_string;




		procedure reset_number is begin
			number := to_bounded_string ("");
		end reset_number;

		range_started : boolean := false;
		range_start, range_end : type_signal_layer;


		procedure warning (layer : in type_signal_layer) is begin
			log (SEVERITY_WARNING, "Multiple occurence of layer "
				& to_string (layer) & " !");
		end warning;



		procedure insert_layer is
			l : constant type_signal_layer := to_signal_layer (to_string (number));
		begin
			if not contains (layer_set, l) then
				insert (layer_set, l);
			else
				warning (l);
			end if;
		end insert_layer;


		procedure insert_range is
			unused_inserted : boolean := false;
		begin
			-- The range must be going upwards:
			if range_start > range_end then
				log (SEVERITY_ERROR, "Layer range must be going upwards !", console => true);
				raise constraint_error;
			else
				for l in range_start .. range_end loop

					if not contains (layer_set, l) then
						insert (layer_set, l);
					else
						warning (l);
					end if;
				end loop;
			end if;
		end insert_range;



		-- Iterates the characters of the given layer term:
		procedure do_parse is

		begin
			for place in layers'first .. layers'last loop
				char := layers (place);

				if place = layers'first and char /= layer_term_start then
					log (SEVERITY_ERROR, "Layer term must start with '" & layer_term_start & "' !", console => true);
					raise constraint_error;

				elsif place = layers'last and char /= layer_term_end then
					log (SEVERITY_ERROR, "Layer term must end with '" & layer_term_end & "' !", console => true);
					raise constraint_error;

				elsif char = layer_term_start then null;

				elsif is_digit (char) then
					number := number & char;

				elsif char = layer_term_separator then

					if range_started then
						range_end := to_signal_layer (to_string (number));
						range_started := false;
						insert_range;
					else
						insert_layer;
					end if;

					reset_number;

				elsif char = layer_term_end then

					if range_started then
						range_end := to_signal_layer (to_string (number));
						range_started := false;
						insert_range;
					else
						insert_layer;
					end if;

				elsif char = layer_term_range then
					range_started := true;
					range_start := to_signal_layer (to_string (number));
					reset_number;

				else
					log (SEVERITY_ERROR, "Invalid character in layer term !", console => true);
					raise constraint_error;
				end if;
			end loop;
		end do_parse;



		procedure do_length_check is begin
			case layers'length is
				when 0 =>
					log (SEVERITY_ERROR, "Layer term must not be empty !",
						log_threshold + 1);

					error := true;

				when 1 =>
					add_signal_layer (layer_set, layers);
					-- CS: works for one digit only !

				when others =>
					-- Parse the characters in "layers":
					do_parse;
			end case;
		end do_length_check;


	begin
		log (text => "build signal layer set from string: "
			& enclose_in_quotes (layers), level => log_threshold);

		log_indentation_up;

		error := false;

		-- Check the number of characters
		-- given in argument "layers":
		do_length_check;

		log_indentation_down;

		return layer_set;
	end to_signal_layers;





	function to_layers (
		layer	: in type_signal_layer)
		return pac_signal_layers.set
	is
		result : pac_signal_layers.set;
	begin
		result.insert (layer);
		return result;
	end to_layers;







	function to_signal_layers (
		line			: in type_fields_of_line;
		log_threshold	: in type_log_level)
		return pac_signal_layers.set
	is

		use pac_signal_layers;
		layers		: pac_signal_layers.set; -- to be returned
		cursor		: pac_signal_layers.cursor;
		inserted	: boolean;
		layer		: type_signal_layer;

		-- we start reading the layer numbers with field 2
		place		: type_field_count_positive := 2;

		error		: boolean;


		function f (
			line		: in type_fields_of_line;
			position	: in type_field_count_positive)
			return string renames get_field;

		field_2			: constant string := f (line, 2);
		field_2_first	: constant positive := field_2'first;
		unused_field_2_last	: constant positive := field_2'last;


	begin
		-- Test the first character of the 2nd field.
		-- If it is the start mark of a layer term like [1, 3, 6-11]
		-- then it must be converted to a set of layers.
		-- Otherwise we assume the layer numbers are given in a
		-- row of discrete layer ids like "1 4 10"
		if field_2 (field_2_first) = layer_term_start then
			layers := to_signal_layers (field_2, log_threshold, error);

		else -- discrete layer ids like "1 4 10"
			while place <= get_field_count (line) loop

				-- get the layer number from current place
				layer := to_signal_layer (f (line, place));

				-- insert the layer number in the container "layers"
				insert (
					container	=> layers,
					new_item	=> layer,
					inserted	=> inserted,
					position	=> cursor);

				-- warn if layer already in container
				if not inserted then

					--log (WARNING, affected_line (line) & "signal layer " & to_string (layer)
					--& " specified multiple times !");

					-- CS raise semantic_error_1 with
					raise constraint_error with
						"ERROR: " & get_affected_line (line)
						& "Signal layer " & to_string (layer)
						& " specified multiple times !";
				end if;

				place := place + 1; -- advance to next place
			end loop;

		end if;

		return layers;
	end to_signal_layers;







	procedure mirror_signal_layers (
		signal_layers	: in out pac_signal_layers.set;
		deepest_layer	: in type_signal_layer)
	is
		mir : pac_signal_layers.set;

		procedure query_layer (l : in pac_signal_layers.cursor) is begin
			mir.insert (1 + deepest_layer - element (l));
		end query_layer;

	begin
		-- query layers one by one and insert the mirrored layer in mir:
		signal_layers.iterate (query_layer'access);

		-- overwrite given layers by mirrored layer set:
		signal_layers := mir;
	end mirror_signal_layers;





	function signal_layer_to_mirror (
		current_layer	: in type_signal_layer;
		bottom_layer	: in type_signal_layer)
		return type_mirror
	is begin
		if current_layer = bottom_layer then
			return MIRROR_ALONG_Y_AXIS;
		else
			return MIRROR_NO;
		end if;
	end signal_layer_to_mirror;




end et_pcb_signal_layers;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
