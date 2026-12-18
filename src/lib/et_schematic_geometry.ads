------------------------------------------------------------------------------
--                                                                          --
--                              SYSTEM ET                                   --
--                                                                          --
--                        SCHEMATIC GEOMETRY BASE                           --
--                                                                          --
--                               S p e c                                    --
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


with et_geometry_1;
with et_geometry_1.et_polygons;
with et_geometry_1.et_polygons.offsetting;

with et_geometry_2a;
with et_geometry_2a.grid;
with et_geometry_2a.path;
-- with et_geometry_2a.contours;

with et_basic_objects;
with et_basic_objects.circle;
with et_basic_objects.arc;
with et_contours;
-- with et_bounding_box;

with et_geometry_2_file_rw;

-- with system.assertions;


package et_schematic_geometry is

--	pragma assertion_policy (check);



	-- IMPORTANT: UNIT IS METRIC MILLIMETERS !!

	distance_digits_left  : constant := 5;
	distance_digits_right : constant := 2; -- 0.01mm

	distance_smallest : constant := 1.0 / (10 ** distance_digits_right);

	type type_distance_model is delta distance_smallest
		digits distance_digits_left + distance_digits_right
		range -0.1 * (10 ** distance_digits_left) ..
			  +0.1 * (10 ** distance_digits_left);



	-- Angle or rotation is in mathematical sense, means:
	-- positive rotation -> counter clock wise
	-- negative rotation -> clock wise

	rotation_digits_left  : constant := 3;
	rotation_digits_right : constant := 1;

	rotation_smallest : constant := 1.0 / (10 ** rotation_digits_right);
	type type_rotation_model is delta rotation_smallest
		digits rotation_digits_left + rotation_digits_right
		range -360.0 .. 360.0;
		-- CS range -360.0 + rotation_smallest .. +360.0 - rotation_smallest ?


	type type_float_model is digits 12;
	-- CS reduce digits. adapt accuracy
	-- when instantiating geometry package. See below.


	-- instantiation of the geometry 1 package:
	package pac_geometry_sch is new et_geometry_1 (
		type_float	=> type_float_model,

		-- For assumed greatest numbers of 999.999..
		-- we have 3 digits left and 9 digits right of comma.
		-- This leads to an accuracy of:
		accuracy	=> 1.0E-9
		-- CS: For numbers greater 999.9 this accuracy is useless.
		);

	use pac_geometry_sch;


	-- instantiation of the geometry 2 package:
	package pac_geometry_2 is new et_geometry_2a (
		pac_geometry_1			=> pac_geometry_sch,
		type_distance			=> type_distance_model,
		axis_max				=> 1_000.0,
		axis_min				=>  -100.0,
		type_rotation			=> type_rotation_model
		);

	use pac_geometry_2;




	package pac_basic_objects is new et_basic_objects (
		pac_geometry	=> pac_geometry_2);


	package pac_basic_objects_circle is new pac_basic_objects.circle;
	package pac_basic_objects_arc is new pac_basic_objects.arc (
		pac_circle => pac_basic_objects_circle);


	-- package pac_bounding_box is new et_bounding_box (
	-- 	pac_objects	=> pac_basic_objects,
	-- 	pac_circle	=> pac_basic_objects_circle,
	-- 	pac_arc		=> pac_basic_objects_arc);


	package pac_contours is new et_contours (
		pac_basic_objects	=> pac_basic_objects,
		pac_circle			=> pac_basic_objects_circle,
		pac_arc				=> pac_basic_objects_arc);
		-- pac_bounding_box	=> pac_bounding_box);


	package pac_grid is new pac_geometry_2.grid;
	package pac_path_and_bend is new pac_geometry_2.path;


	-- These packages are never used in schematic but are
	-- required for instantiation of some generic packages:
	-- package pac_contours is new pac_geometry_2.contours;
	package pac_polygons is new pac_geometry_sch.et_polygons;
	package pac_polygon_offsetting is new pac_polygons.offsetting;


	-- For operations that write liness and circles in a file:
	package pac_file_rw is new et_geometry_2_file_rw (
		pac_contours	=> pac_contours);
	-- CS use it when saving the module in a file
	-- CS use it when saving symbols in a file


	-- In headless mode this accuracy should be used
	-- when locating objects inside a particual zone:
	accuracy_default : constant type_zone_radius := 2.0;
	-- CS: should be a general setting for schematic and symbol editor in the future



--	rotation_delta : constant := 90;
--	rotation_min : constant := -270;
--	rotation_max : constant :=  270;
--	pragma assertion_policy (check);
--	subtype type_rotation is integer range rotation_min .. rotation_max
--		with dynamic_predicate => type_rotation mod rotation_delta = 0;


	rotation_relative_min : constant type_rotation_model := -90.0;
	rotation_relative_max : constant type_rotation_model := 180.0;

	subtype type_rotation_relative is type_rotation_model range
		rotation_relative_min .. rotation_relative_max;



end et_schematic_geometry;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
