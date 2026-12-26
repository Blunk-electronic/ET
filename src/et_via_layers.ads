------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                          VIA SIGNAL LAYERS                               --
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
--
-- DESCRIPTION:
--
-- This package describes the signal layers of a via
-- and associated primitive subprograms.
--
--
--   history of changes:
--
--   to do:


with et_pcb_signal_layers;		use et_pcb_signal_layers;


package et_via_layers is



	-- For blind or buried vias use this type.
	-- This is about inner layers only:
	subtype type_via_inner_layer is type_signal_layer range
		type_signal_layer'first + 1 -- the topmost inner layer
		..
		type_signal_layer'last - 1; -- the deepest inner layer.
		-- NOTE: The upper end of the range defined here does not
		-- suffice. The deepest inner layer of a particular buried or blind
		-- via must be validated against the pcb layer stack of the board.


	-- This is for buried vias. They never use
	-- outer signal layers but only inner layers:
	type type_buried_layers is record
		-- The topmost signal layer of the via:
		upper	: type_via_inner_layer := type_via_inner_layer'first;
		-- CS rename to top

		-- The deepest signal layer of the via:
		lower	: type_via_inner_layer := type_via_inner_layer'first;
		-- CS rename to bottom

		-- NOTE: It is reasonable to use as default the
		-- same as for the upper layer. The last value in
		-- range type_via_inner_layer would always produce a lower
		-- layer much deeper than the deepest layer of the stack.
	end record;



	-- Converts two strings like "2" and "6" to a type_buried_layers.
	-- Checks the layers. The layers must be inner layers. Otherwise
	-- exception error is raised.
	function to_buried_layers (
		upper, lower	: in string; -- 2, 6
		bottom			: in type_signal_layer) -- 16
		return type_buried_layers;



	function to_string (
		layers : in type_buried_layers)
		return string;




end et_via_layers;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
