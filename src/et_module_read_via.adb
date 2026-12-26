------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                         MODULE READ / VIAS                               --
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
-- To Do:
-- - clean up
--
--
--


-- with ada.text_io;			use ada.text_io;
with et_keywords;					use et_keywords;

with et_pcb_signal_layers;			use et_pcb_signal_layers;
with et_design_rules_board;			use et_design_rules_board;
with et_board_geometry;				use et_board_geometry;

with et_via_category;				use et_via_category;
with et_via_layers;					use et_via_layers;
with et_via;						use et_via;
with et_vias;

with et_drill;						use et_drill;

with et_module_read_nets;

with et_board_ops_signal_layers;	use et_board_ops_signal_layers;



package body et_module_read_via is

	use pac_geometry_2;
	use pac_basic_objects;

	-- via_place			: type_vector_model;
	via_position		: type_object_with_rotation;
	via_diameter		: type_drill_size;
	via_category		: type_via_category;
	via_restring_inner	: type_restring_width; -- CS default DRC
	via_restring_outer	: type_restring_width; -- CS default DRC
	via_layers_buried	: type_buried_layers;
	via_layer_blind		: type_via_inner_layer;



	procedure read_via (
		module_cursor	: in pac_generic_modules.cursor;
		line			: in type_fields_of_line)
	is
		use et_board_geometry.pac_geometry_2;
		use et_vias;
		kw : constant string := f (line, 1);
	begin
		-- CS: In the following: set a corresponding parameter-found-flag
		if kw = keyword_position then -- position x 22.3 y 23.3 rotation 0.0
			expect_field_count (line, 5);

			-- extract the position starting at field 2 of line
			set_position (via_position, line, 2);

		elsif kw = keyword_via_category then -- category through/buried/...
			expect_field_count (line, 2);
			via_category := to_via_category (f (line, 2));

		elsif kw = keyword_diameter then -- diameter 0.35
			expect_field_count (line, 2);
			via_diameter := to_distance (f (line, 2));
			-- CS validate against dru settings

		elsif kw = keyword_restring_outer then -- restring_outer 0.3
			expect_field_count (line, 2);
			via_restring_outer := to_distance (f (line, 2));
			-- CS validate against dru settings

		elsif kw = keyword_restring_inner then -- restring_inner 0.34
			expect_field_count (line, 2);
			via_restring_inner := to_distance (f (line, 2));
			-- CS validate against dru settings

		elsif kw = keyword_layers then -- layers 2 3 (for buried via only)
			expect_field_count (line, 3);
			via_layers_buried := to_buried_layers (
						upper	=> f (line, 2),
						lower	=> f (line, 3),
						bottom	=> get_deepest_conductor_layer (module_cursor));

		elsif kw = keyword_destination then -- destination 15 (for blind via only)
			expect_field_count (line, 2);
			via_layer_blind := to_signal_layer (f (line, 2));
			-- CS exception rises if layer out of range (i.e. less than 2).
			--validate_signal_layer (via_layers_buried.lower);

		else
			invalid_keyword (kw);
		end if;

	end read_via;







	procedure build_via is
		use et_module_read_nets;
		use et_vias;
		use pac_vias;


		procedure build_through is
			via : type_via (THROUGH);
		begin
			set_place (via, get_place (via_position));
			set_rotation (via, get_rotation (via_position));

			set_diameter (via, via_diameter);
			set_restring_inner (via, via_restring_inner);
			set_restring_outer (via, via_restring_outer);

			route.vias.append (via);
		end build_through;


		procedure build_blind_from_top is
			via : type_via (BLIND_DRILLED_FROM_TOP);
		begin
			set_place (via, get_place (via_position));
			set_rotation (via, get_rotation (via_position));

			set_diameter (via, via_diameter);
			set_restring_inner (via, via_restring_inner);
			set_restring_top (via, via_restring_outer);
			set_bottom_layer (via, via_layer_blind);

			-- CS validate via_layer_blind. must be higher than
			-- deepest used layer.

			route.vias.append (via);
		end build_blind_from_top;


		procedure build_blind_from_bottom is
			via : type_via (BLIND_DRILLED_FROM_BOTTOM);
		begin
			set_place (via, get_place (via_position));
			set_rotation (via, get_rotation (via_position));

			set_diameter (via, via_diameter);
			set_restring_inner (via, via_restring_inner);
			set_restring_bottom (via, via_restring_outer);
			set_top_layer (via, via_layer_blind);

			-- CS validate via_layer_blind. must be lower than
			-- top layer and higher than deepest used layer.

			route.vias.append (via);
		end build_blind_from_bottom;


		procedure build_buried is
			via : type_via (BURIED);
		begin
			set_place (via, get_place (via_position));
			set_rotation (via, get_rotation (via_position));

			set_diameter (via, via_diameter);
			set_restring_inner (via, via_restring_inner);
			set_buried_layers (via, via_layers_buried);

			-- CS validate via_layers_buried. must be higher than
			-- deepst used layer.

			route.vias.append (via);
		end build_buried;


	begin
		-- insert via in route.vias
		case via_category is
			when THROUGH => build_through;

			when BLIND_DRILLED_FROM_TOP => build_blind_from_top;

			when BLIND_DRILLED_FROM_BOTTOM => build_blind_from_bottom;

			when BURIED => build_buried;
		end case;

		-- clean up:
		reset_position (via_position);
		via_diameter := type_drill_size'first;
		via_category := via_category_default;
		via_layers_buried := (others => <>);
		via_layer_blind := type_via_inner_layer'first;
		-- CS
		-- via_restring_inner := DRC ?
		-- via_restring_outer :=
	end build_via;



end et_module_read_via;


-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
