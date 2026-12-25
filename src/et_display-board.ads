------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                         LAYER DISPLAY BOARD                              --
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
-- DESCRIPTION:
--
-- This package is about displayed layers.
-- The term "layer" stands for:
-- 1. Objects on top or bottom side.
-- 2. Board contours.
-- 3. Signal layers (conducting material)
--
--
--  To Do:
--
--


with et_pcb_sides;				use et_pcb_sides;
with et_pcb_signal_layers;		use et_pcb_signal_layers;


package et_display.board is

	type type_layer_status_paired is record
		top, bottom : type_layer_status := OFF;
	end record;


	type type_layer_status_conductors
	is array (type_signal_layer'first .. type_signal_layer'last)
		of type_layer_status;


--	type type_vias is array (type_signal_layer'first .. type_signal_layer'last)
--		of type_layer_status;

	type type_layer_status_route_restrict
	is array (type_signal_layer'first .. type_signal_layer'last)
		of type_layer_status;

	type type_layer_status_via_restrict
	is array (type_signal_layer'first .. type_signal_layer'last)
		of type_layer_status;




	type type_layer_display_status is private;






-- BOARD OUTLINE:

	function is_outline_displayed (
		layers	: in type_layer_display_status)
		return boolean;


	procedure display_outline (
		layers	: in out type_layer_display_status;
		status	: in type_layer_status := ON);





-- PLATED MILLINGS:

	function is_plated_millings_displayed (
		layers	: in type_layer_display_status)
		return boolean;





-- SILKSCREEN:

	function is_silkscreen_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean;


	procedure display_silkscreen (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON);




-- ASSEMBLY DOCUMENTATION:

	function is_assy_doc_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean;


	procedure display_assy_doc (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON);




-- KEEPOUT:

	function is_keepout_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean;


	procedure display_keepout (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON);





-- STOPMASK:

	function is_stopmask_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean;


	procedure display_stopmask (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON);





-- STENCIL:

	function is_stencil_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean;


	procedure display_stencil (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON);




-- ORIGINS:

	function is_device_origins_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean;


	procedure display_device_origins (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON);




-- RATSNEST:

	function is_ratsnest_displayed (
		layers	: in type_layer_display_status)
		return boolean;


	procedure display_ratsnest (
		layers	: in out type_layer_display_status;
		status	: in type_layer_status := ON);





-- CONDUCTOR LAYERS:

	-- Returns true if any conductor layer is enabled:
	function conductors_displayed (
		layers	: in type_layer_display_status)
		return boolean;


	-- Returns true if any inner conductor layer is enabled.
	-- The deepest conductor layer of the board must be provided:
	function inner_conductors_displayed (
		layers			: in type_layer_display_status;
		deepest_layer	: in type_signal_layer)
		return boolean;


	-- Returns true if the given conductor layer is enabled:
	function conductor_displayed (
		layers	: in type_layer_display_status;
		layer	: in type_signal_layer)
		return boolean;


	-- Enables the given conductor layer:
	procedure display_conductor (
		layers	: in out type_layer_display_status;
		layer	: in type_signal_layer;
		status	: in type_layer_status := ON);


	-- Enables the given set of conductor layers:
	procedure display_conductors (
		layers		: in out type_layer_display_status;
		layer_set	: in pac_signal_layers.set;
		status		: in type_layer_status := ON);


	-- Returns all enabled conductor layers
	-- as a string like "1..4,7,10..32"
	function get_displayed_conductors (
		layers	: in type_layer_display_status)
		return string;


	-- Returns all enabled conductor layers in a set:
	function get_displayed_conductors (
		layers	: in type_layer_display_status)
		return pac_signal_layers.set;




-- VIAS:

	-- Returns true if via layer is enabled:
	function vias_displayed (
		layers	: in type_layer_display_status)
		return boolean;
	-- CS: currently not used and probably
	-- not required.

	-- Enables the via layer layer:
	procedure display_vias (
		layers	: in out type_layer_display_status;
		status	: in type_layer_status := ON);




-- ROUTE RESTRICT:

	-- Returns true if any route restrict layer is enabled:
	function route_restrict_displayed (
		layers	: in type_layer_display_status)
		return boolean;


	-- Returns true if the given route restrict layer is enabled:
	function route_restrict_displayed (
		layers	: in type_layer_display_status;
		layer	: in type_signal_layer)
		return boolean;


	-- Returns true if at least one of the
	-- given route restrict layers is enabled.
	function route_restrict_displayed (
		layers		: in type_layer_display_status;
		layers_set	: in pac_signal_layers.set)
		return boolean;


	-- Returns true if the route restrict layer
	-- on TOP/BOTTOM is enabled:
	-- The deepest conductor layer of the board must be provided:
	function route_restrict_displayed (
		layers			: in type_layer_display_status;
		face			: in type_face;
		deepest_layer	: in type_signal_layer)
		return boolean;


	-- Enables the given route restrict layer:
	procedure display_route_restrict (
		layers	: in out type_layer_display_status;
		layer	: in type_signal_layer;
		status	: in type_layer_status := ON);


	-- Enables the given set of route restrict layers:
	procedure display_route_restrict (
		layers		: in out type_layer_display_status;
		layer_set	: in pac_signal_layers.set;
		status		: in type_layer_status := ON);




-- VIA RESTRICT:

	-- Returns true if any via restrict layer is enabled:
	function via_restrict_displayed (
		layers	: in type_layer_display_status)
		return boolean;


	-- Returns true if the given via restrict layer is enabled:
	function via_restrict_displayed (
		layers	: in type_layer_display_status;
		layer	: in type_signal_layer)
		return boolean;


	-- Returns true if at least one of the
	-- given via restrict layers is enabled.
	function via_restrict_displayed (
		layers		: in type_layer_display_status;
		layers_set	: in pac_signal_layers.set)
		return boolean;


	-- Returns true if the via restrict layer
	-- on TOP/BOTTOM is enabled.
	-- The deepest conductor layer of the board must be provided:
	function via_restrict_displayed (
		layers			: in type_layer_display_status;
		face			: in type_face;
		deepest_layer	: in type_signal_layer)
		return boolean;


	-- Enables the given via restrict layer:
	procedure display_via_restrict (
		layers	: in out type_layer_display_status;
		layer 	: in type_signal_layer;
		status	: in type_layer_status := ON);


	-- Enables the given set of via restrict layers:
	procedure display_via_restrict (
		layers		: in out type_layer_display_status;
		layer_set	: in pac_signal_layers.set;
		status		: in type_layer_status := ON);




private

	type type_layer_display_status is record
		outline			: type_layer_status := ON;
		plated_millings	: type_layer_status := ON;

		silkscreen		: type_layer_status_paired := (top => ON, bottom => OFF);
		assy_doc		: type_layer_status_paired := (top => ON, bottom => OFF);
		keepout			: type_layer_status_paired := (others => OFF);
		stopmask		: type_layer_status_paired := (others => OFF);
		stencil			: type_layer_status_paired := (others => OFF);
		device_origins	: type_layer_status_paired := (others => ON);
		-- CS text_origins (for texts and placeholders) ?

		ratsnest		: type_layer_status := ON;


		-- By default conductor layers 1..4 are displayed:
		conductors		: type_layer_status_conductors := (
							1 => ON,
							2 => ON,
							3 => ON,
							4 => ON,
							others => OFF);

		--vias			: type_vias := (others => OFF);
		vias			: type_layer_status := ON; -- CS really useful ?
		route_restrict	: type_layer_status_route_restrict := (others => OFF);
		via_restrict	: type_layer_status_via_restrict := (others => OFF);
	end record;


end et_display.board;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
