------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                             VIA MODEL                                    --
--                                                                          --
--                              B o d y                                     --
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
with et_contour_to_polygon;
with ada.strings;					use ada.strings;

with et_exceptions;					use et_exceptions;

package body et_via is


	function to_micro_vias_allowed (allowed : in string)
		return type_micro_vias_allowed
	is (type_micro_vias_allowed'value (allowed));


	function to_string (allowed : in type_micro_vias_allowed)
		return string
	is (" micro vias allowed " & type_micro_vias_allowed'image (allowed));







-- DIAMETER:

	function get_diameter (
		via		: in type_via)
		return type_drill_size
	is (via.diameter);


	procedure set_diameter (
		via			: in out type_via;
		diameter	: in type_drill_size)
	is begin
		via.diameter := diameter;
	end set_diameter;





	function get_bounding_box (
		via : in type_via)
		return type_area
	is
		b : type_area;
		circle : type_circle;
		restring : type_distance_positive;
	begin
		case via.category is
			when THROUGH =>
				restring := get_greatest (via.restring_inner, via.restring_outer);

			when BLIND_DRILLED_FROM_TOP =>
				restring := get_greatest (via.restring_inner, via.restring_top);

			when BLIND_DRILLED_FROM_BOTTOM =>
				restring := get_greatest (via.restring_inner, via.restring_bottom);

			when BURIED =>
				restring := via.restring_inner;
		end case;

		set_place (circle, get_place (via));
		set_radius (circle, 0.5 * via.diameter + restring);

		b := get_bounding_box (circle => circle, width => 0.0);
		return b;
	end get_bounding_box;



	function get_category (
		via : in type_via)
		return type_via_category
	is (via.category);



-- RESTRING:

	function get_restring_inner (
		via		: in type_via)
		return type_restring_width
	is (via.restring_inner);


	procedure set_restring_inner (
		via		: in out type_via;
		width 	: in type_restring_width)
	is begin
		via.restring_inner := width;
	end set_restring_inner;



	function get_restring_outer (
		via		: in type_via)
		return type_restring_width
	is (via.restring_outer);


	procedure set_restring_outer (
		via		: in out type_via;
		width 	: in type_restring_width)
	is begin
		via.restring_outer := width;
	end set_restring_outer;




	function get_restring_top (
		via		: in type_via)
		return type_restring_width
	is (via.restring_top);


	procedure set_restring_top (
		via		: in out type_via;
		width 	: in type_restring_width)
	is begin
		via.restring_top := width;
	end set_restring_top;




	function get_restring_bottom (
		via		: in type_via)
		return type_restring_width
	is (via.restring_bottom);


	procedure set_restring_bottom (
		via		: in out type_via;
		width 	: in type_restring_width)
	is begin
		via.restring_bottom := width;
	end set_restring_bottom;





-- SIGNAL LAYER:


	function get_bottom_layer (
		via		: in type_via)
		return type_via_inner_layer
	is (via.lower);


	procedure set_bottom_layer (
		via		: in out type_via;
		bottom	: in type_via_inner_layer)
	is begin
		via.lower := bottom;
	end set_bottom_layer;


	function get_top_layer (
		via		: in type_via)
		return type_via_inner_layer
	is (via.upper);


	procedure set_top_layer (
		via		: in out type_via;
		top		: in type_via_inner_layer)
	is begin
		via.upper := top;
	end set_top_layer;




	function get_buried_layers (
		via		: in type_via)
		return type_buried_layers
	is (via.layers);


	procedure set_buried_layers (
		via		: in out type_via;
		layers	: in type_buried_layers)
	is begin
		via.layers := layers;
	end set_buried_layers;


	function get_buried_top_layer (
		via		: in type_via)
		return type_via_inner_layer
	is (via.layers.upper);


	procedure set_buried_top_layer (
		via		: in out type_via;
		layer	: in type_via_inner_layer)
	is begin
		via.layers.upper := layer;
	end set_buried_top_layer;


	function get_buried_bottom_layer (
		via		: in type_via)
		return type_via_inner_layer
	is (via.layers.lower);


	procedure set_buried_bottom_layer (
		via		: in out type_via;
		layer	: in type_via_inner_layer)
	is begin
		via.layers.lower := layer;
	end set_buried_bottom_layer;








	function buried_via_uses_layer (
		via		: in type_via;
		layer	: in type_signal_layer)
		return boolean
	is
		-- if the given via is not buried, then an
		-- exception is raised here,
		-- because only buried vias have the element "layers":
		subtype stack is type_via_inner_layer
			range via.layers.upper .. via.layers.lower;
	begin
		if layer in stack then
			return true;
		else
			return false;
		end if;
	end buried_via_uses_layer;




	function blind_via_uses_layer (
		via		: in type_via;
		layer	: in type_signal_layer;
		bottom	: in type_signal_layer := type_signal_layer'last)
		return boolean
	is begin
		case via.category is
			when BLIND_DRILLED_FROM_TOP =>
				declare
					-- CS: remove this statement once the
					-- following statement has been proven correct:

					-- subtype stack is type_via_inner_layer
					-- 	range type_signal_layer'first + 1 .. via.lower;

					subtype stack is type_signal_layer
						range type_signal_layer'first .. via.lower;
					-- CS: correct ?
				begin
					if layer in stack then
						return true;
					else
						return false;
					end if;
				end;

			when BLIND_DRILLED_FROM_BOTTOM =>
				declare
					-- CS: remove this statement once the
					-- following statement has been proven correct:

					-- subtype stack is type_via_inner_layer
					-- 	range via.upper .. bottom - 1;

					subtype stack is type_signal_layer
						range via.upper .. bottom;
					-- CS: correct ?
				begin
					if layer in stack then
						return true;
					else
						return false;
					end if;
				end;

			when others => raise constraint_error;
		end case;
	end blind_via_uses_layer;




	function in_layer (
		via		: in type_via;
		layer	: in type_signal_layer;
		bottom	: in type_signal_layer)
		return boolean
	is
		result : boolean := false;
	begin
		case get_category (via) is
			when THROUGH =>
				-- A through via is connected with
				-- every signal layer:
				result := true;

			when BLIND_DRILLED_FROM_TOP | BLIND_DRILLED_FROM_BOTTOM =>
				if blind_via_uses_layer (via, layer, bottom) then
					result := true;
				end if;

			when BURIED =>
				if buried_via_uses_layer (via, layer) then
					result := true;
				end if;
		end case;

		return result;
	end in_layer;



	function in_area_and_in_layer (
		via		: in type_via;
		area	: in type_area;
		layer	: in type_signal_layer;
		bottom	: in type_signal_layer)
		return boolean
	is begin
		if in_area (via, area) and then
			in_layer (via, layer, bottom) then
			return true;
		else
			return false;
		end if;
	end in_area_and_in_layer;





	function in_area_and_in_any_layer (
		via		: in type_via;
		area	: in type_area;
		layers	: in pac_signal_layers.set;
		bottom	: in type_signal_layer)
		return boolean
	is
		result : boolean := false;

		use pac_signal_layers;
		layer_cursor : pac_signal_layers.cursor := layers.first;

		procedure query_layer (
			layer : type_signal_layer)
		is begin
			result := in_area_and_in_layer (
				via, area, layer, bottom);
		end query_layer;

	begin
		-- Iterate through the given layer set
		-- and test if the given via is in the
		-- given area and in the candidate signal layer.
		-- On match, abort the loop and return true:
		while has_element (layer_cursor) loop
			query_element (layer_cursor, query_layer'access);

			if result = true then
				exit;
			end if;

			next (layer_cursor);
		end loop;

		return result;
	end in_area_and_in_any_layer;






	function to_string (
		via : in type_via)
	return string is

		function get_misc return string is begin
			case via.category is
				when THROUGH =>
					return ""; -- nothing special

				when BLIND_DRILLED_FROM_TOP =>
					return " / restr. top:" & to_string (via.restring_top)
						& " / deepest layer:" & to_string (via.lower);

				when BLIND_DRILLED_FROM_BOTTOM =>
					return " / restr. bottom:" & to_string (via.restring_bottom)
						& " / hightest layer:" & to_string (via.upper);

				when BURIED =>
					return " / layers:" & to_string (via.layers);
			end case;
		end get_misc;

	begin
		return "via: " & get_position (via) -- CS: sufficient ?
			& " / CAT: " & to_string (via.category)
			& " / restr. inner: " & to_string (via.restring_inner)
			& get_misc;
	end to_string;




	function to_buried_layers (
		upper, lower	: in string; -- 2, 6
		bottom			: in type_signal_layer) -- 16
		return type_buried_layers
	is
		u, l : type_signal_layer;
		layers : type_buried_layers; -- to be returned

		text : constant string := " invalid. Must be an inner signal layer !";
	begin
		u := to_signal_layer (upper);
		l := to_signal_layer (lower);

		-- Validate upper layer:
		if u > type_signal_layer'first and u < bottom then
			layers.upper := u;
		else
			raise semantic_error_1 with
				"ERROR: Layer " & upper & text;
		end if;

		-- Validate lower layer:
		if u < l then
			if l < bottom then
				layers.lower := l;
			else
				raise semantic_error_1 with
					"ERROR: Layer " & lower & text;
			end if;
		else
			raise semantic_error_1 with
				"ERROR: The lower layer must be deeper than " & upper & " !";
		end if;

		return layers;
	end to_buried_layers;



	function to_string (layers : in type_buried_layers)
		return string
	is (to_string (layers.upper) & space & to_string (layers.lower));



	function to_polygon (
		position	: in type_vector_model;
		restring	: in type_restring_width;
		diameter	: in type_drill_size;
		tolerance	: in type_distance_positive)
		return type_polygon
	is
		use et_contour_to_polygon;
	begin
		return optimize_edges ((
			edges => (to_edges (
				circle		=> type_circle (to_circle (position, restring + diameter * 0.5)),
				mode		=> EXPAND,
				tolerance	=> tolerance)),

			others => <>)); -- boundaries not computed here

	end to_polygon;


end et_via;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
