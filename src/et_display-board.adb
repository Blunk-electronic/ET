------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                         LAYER DISPLAY BOARD                              --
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
-- To Do:
--
--
--

-- with ada.text_io;			use ada.text_io;
with ada.strings;
with ada.strings.unbounded;

package body et_display.board is


-- OUTLINE:

	function is_outline_displayed (
		layers	: in type_layer_display_status)
		return boolean
	is (layers.outline = ON);



	procedure display_outline (
		layers	: in out type_layer_display_status;
		status	: in type_layer_status := ON)
	is begin
		layers.outline := status;
	end display_outline;





-- PLATED MILLINGS:

	function is_plated_millings_displayed (
		layers	: in type_layer_display_status)
		return boolean
	is (layers.plated_millings = ON);




-- SILKSCREEN:

	function is_silkscreen_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.silkscreen.top = ON then return true; end if;
			when BOTTOM =>
				if layers.silkscreen.bottom = ON then return true; end if;
		end case;
		return false;
	end is_silkscreen_displayed;



	procedure display_silkscreen (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON)
	is begin
		case face is
			when TOP => layers.silkscreen.top := status;
			when BOTTOM => layers.silkscreen.bottom := status;
		end case;
	end display_silkscreen;





-- ASSEMBLY DOCUMENTATION:

	function is_assy_doc_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.assy_doc.top = ON then return true; end if;
			when BOTTOM =>
				if layers.assy_doc.bottom = ON then return true; end if;
		end case;
		return false;
	end is_assy_doc_displayed;



	procedure display_assy_doc (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON)
	is begin
		case face is
			when TOP => layers.assy_doc.top := status;
			when BOTTOM => layers.assy_doc.bottom := status;
		end case;
	end display_assy_doc;





-- KEEPOUT:

	function is_keepout_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.keepout.top = ON then return true; end if;
			when BOTTOM =>
				if layers.keepout.bottom = ON then return true; end if;
		end case;
		return false;
	end is_keepout_displayed;



	procedure display_keepout (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON)
	is begin
		case face is
			when TOP => layers.keepout.top := status;
			when BOTTOM => layers.keepout.bottom := status;
		end case;
	end display_keepout;







-- STOPMASK:

	function is_stopmask_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.stopmask.top = ON then return true; end if;
			when BOTTOM =>
				if layers.stopmask.bottom = ON then return true; end if;
		end case;
		return false;
	end is_stopmask_displayed;



	procedure display_stopmask (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON)
	is begin
		case face is
			when TOP => layers.stopmask.top := status;
			when BOTTOM => layers.stopmask.bottom := status;
		end case;
	end display_stopmask;





-- STENCIL:

	function is_stencil_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.stencil.top = ON then return true; end if;
			when BOTTOM =>
				if layers.stencil.bottom = ON then return true; end if;
		end case;
		return false;
	end is_stencil_displayed;



	procedure display_stencil (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON)
	is begin
		case face is
			when TOP => layers.stencil.top := status;
			when BOTTOM => layers.stencil.bottom := status;
		end case;
	end display_stencil;






-- ORIGINS:

	function is_device_origins_displayed (
		layers	: in type_layer_display_status;
		face	: in type_face)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.device_origins.top = ON then return true; end if;
			when BOTTOM =>
				if layers.device_origins.bottom = ON then return true; end if;
		end case;
		return false;
	end is_device_origins_displayed;




	procedure display_device_origins (
		layers	: in out type_layer_display_status;
		face	: in type_face;
		status	: in type_layer_status := ON)
	is begin
		case face is
			when TOP => layers.device_origins.top := status;
			when BOTTOM => layers.device_origins.bottom := status;
		end case;
	end display_device_origins;






-- RATSNEST:

	function is_ratsnest_displayed (
		layers	: in type_layer_display_status)
		return boolean
	is (layers.ratsnest = ON);


	procedure display_ratsnest (
		layers	: in out type_layer_display_status;
		status	: in type_layer_status := ON)
	is begin
		layers.ratsnest := status;
	end display_ratsnest;





-- CONDUCTOR LAYERS:

	function conductors_displayed (
		layers	: in type_layer_display_status)
		return boolean
	is begin
		for r in type_layer_status_conductors'first
			.. type_layer_status_conductors'last loop
			if layers.conductors (r) = ON then
				return true;
			end if;
		end loop;

		return false;
	end conductors_displayed;



	function inner_conductors_displayed (
		layers			: in type_layer_display_status;
		deepest_layer	: in type_signal_layer)
		return boolean is
	begin
		for r in type_layer_status_conductors'first + 1
			.. deepest_layer - 1 loop
			if layers.conductors (r) = ON then
				return true;
			end if;
		end loop;

		return false;
	end inner_conductors_displayed;



	function conductor_displayed (
		layers	: in type_layer_display_status;
		layer	: in type_signal_layer)
		return boolean
	is (layers.conductors (layer) = ON);



	procedure display_conductor (
		layers	: in out type_layer_display_status;
		layer	: in type_signal_layer;
		status	: in type_layer_status := ON)
	is begin
		layers.conductors (layer) := status;
	end display_conductor;



	procedure display_conductors (
		layers		: in out type_layer_display_status;
		layer_set	: in pac_signal_layers.set;
		status		: in type_layer_status := ON)
	is
		use pac_signal_layers;

		procedure query_layer (
			c : in pac_signal_layers.cursor)
		is
			ly : type_signal_layer renames element (c);
		begin
			-- Enable the candidate layer in
			-- the given layers:
			layers.conductors (ly) := status;
		end query_layer;

	begin
		-- Iterate the given layer set:
		layer_set.iterate (query_layer'access);
	end display_conductors;




	function get_displayed_conductors (
		layers	: in type_layer_display_status)
		return string
	is
		use ada.strings;
		use ada.strings.unbounded;

		ly : unbounded_string;
		separator_1 : constant character := ',';
		separator_2 : constant string := "..";

		in_range : boolean := false;
		min, max : type_signal_layer := type_signal_layer'first;
	begin
		for l in type_signal_layer'first .. type_signal_layer'last loop

			if layers.conductors (l) = ON then
				if not in_range then
					min := l;
					in_range := true;
				end if;

			else -- OFF
				if in_range then
					max := l - 1;
					in_range := false;

					if min = max then -- avoids output like "2..2"
						ly := ly & to_unbounded_string (to_string (min) & separator_1);
					else
						ly := ly & to_unbounded_string (to_string (min) &
								separator_2 & to_string (max) & separator_1);
					end if;

				end if;
			end if;

		end loop;

		-- Remove the trailing separator_1:
		return slice (ly, 1, length (ly) - 1);
	end get_displayed_conductors;





	function get_displayed_conductors (
		layers	: in type_layer_display_status)
		return pac_signal_layers.set
	is
		result : pac_signal_layers.set;
	begin
		for l in type_signal_layer'first .. type_signal_layer'last loop
			if layers.conductors (l) = ON then
				result.insert (l);
			end if;
		end loop;

		return result;
	end get_displayed_conductors;






-- VIAS:

	function vias_displayed (
		layers	: in type_layer_display_status)
		return boolean
	is (layers.vias = ON);


	procedure display_vias (
		layers	: in out type_layer_display_status;
		status	: in type_layer_status := ON)
	is begin
		layers.vias := status;
	end display_vias;






-- ROUTE RESTRICT:

	function route_restrict_displayed (
		layers	: in type_layer_display_status)
		return boolean
	is begin
		for r in type_layer_status_route_restrict'first
			.. type_layer_status_route_restrict'last loop
			if layers.route_restrict (r) = ON then
				return true;
			end if;
		end loop;

		return false;
	end route_restrict_displayed;



	function route_restrict_displayed (
		layers	: in type_layer_display_status;
		layer	: in type_signal_layer)
		return boolean
	is (layers.route_restrict (layer) = ON);



	function route_restrict_displayed (
		layers		: in type_layer_display_status;
		layers_set	: in pac_signal_layers.set)
		return boolean
	is
		result : boolean := false;
	begin
		for r in type_layer_status_route_restrict'first
			.. type_layer_status_route_restrict'last loop

			if layers.route_restrict (r) = ON then
				if layers_set.contains (r) then
					result := true;
					exit; -- no need to probe remaining layers
				end if;
			end if;

		end loop;

		return result;
	end route_restrict_displayed;



	function route_restrict_displayed (
		layers			: in type_layer_display_status;
		face			: in type_face;
		deepest_layer	: in type_signal_layer)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.route_restrict (1) = ON then return true; end if;
			when BOTTOM =>
				if layers.route_restrict (deepest_layer) = ON then return true; end if;
		end case;
		return false;
	end route_restrict_displayed;



	procedure display_route_restrict (
		layers	: in out type_layer_display_status;
		layer	: in type_signal_layer;
		status	: in type_layer_status := ON)
	is begin
		layers.route_restrict (layer) := status;
	end display_route_restrict;




	procedure display_route_restrict (
		layers		: in out type_layer_display_status;
		layer_set	: in pac_signal_layers.set;
		status		: in type_layer_status := ON)
	is
		use pac_signal_layers;

		procedure query_layer (
			c : in pac_signal_layers.cursor)
		is
			ly : type_signal_layer renames element (c);
		begin
			-- Enable the candidate layer in
			-- the given layers:
			layers.route_restrict (ly) := status;
		end query_layer;

	begin
		-- Iterate the given layer set:
		layer_set.iterate (query_layer'access);
	end display_route_restrict;






-- VIA RESTRICT:

	function via_restrict_displayed (
		layers	: in type_layer_display_status)
		return boolean
	is begin
		for r in type_layer_status_via_restrict'first
		.. type_layer_status_via_restrict'last loop
			if layers.via_restrict (r) = ON then
				return true;
			end if;
		end loop;

		return false;
	end via_restrict_displayed;



	function via_restrict_displayed (
		layers	: in type_layer_display_status;
		layer	: in type_signal_layer)
		return boolean
	is (layers.via_restrict (layer) = ON);



	function via_restrict_displayed (
		layers		: in type_layer_display_status;
		layers_set	: in pac_signal_layers.set)
		return boolean
	is
		result : boolean := false;
	begin
		for r in type_layer_status_via_restrict'first
		.. type_layer_status_via_restrict'last loop

			if layers.via_restrict (r) = ON then
				if layers_set.contains (r) then
					result := true;
					exit; -- no need to probe remaining layers
				end if;
			end if;

		end loop;

		return result;
	end via_restrict_displayed;



	function via_restrict_displayed (
		layers			: in type_layer_display_status;
		face			: in type_face;
		deepest_layer	: in type_signal_layer)
		return boolean
	is begin
		case face is
			when TOP =>
				if layers.via_restrict (1) = ON then return true; end if;
			when BOTTOM =>
				if layers.via_restrict (deepest_layer) = ON then return true; end if;
		end case;
		return false;
	end via_restrict_displayed;





	procedure display_via_restrict (
		layers	: in out type_layer_display_status;
		layer 	: in type_signal_layer;
		status	: in type_layer_status := ON)
	is begin
		layers.via_restrict (layer) := status;
	end display_via_restrict;




	procedure display_via_restrict (
		layers		: in out type_layer_display_status;
		layer_set	: in pac_signal_layers.set;
		status		: in type_layer_status := ON)
	is
		use pac_signal_layers;

		procedure query_layer (
			c : in pac_signal_layers.cursor)
		is
			ly : type_signal_layer renames element (c);
		begin
			-- Enable the candidate layer in
			-- the given layers:
			layers.via_restrict (ly) := status;
		end query_layer;

	begin
		-- Iterate the given layer set:
		layer_set.iterate (query_layer'access);
	end display_via_restrict;


end et_display.board;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
