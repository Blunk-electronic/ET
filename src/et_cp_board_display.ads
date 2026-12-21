------------------------------------------------------------------------------
--                                                                          --
--                             SYSTEM ET                                    --
--                                                                          --
--                COMMAND PROCESSOR / BOARD / LAYER DISPLAY                 --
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
--   ToDo:
-- - propose arguments if command incomplete

with et_generic_modules;			use et_generic_modules;
with et_logging;					use et_logging;
with et_cmd_sts;					use et_cmd_sts;



package et_cp_board_display is


	-- Parses a command that enables or disables
	-- the board outline.
	-- Example: "board demo display outline on/off"
	-- If on/off is left off, then the outline will be enabled:
	procedure display_outline (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level);


	-- Parses a command that enables or disables
	-- the ratsnest (airwires).
	-- Example: "board demo display ratsnest on/off"
	-- If on/off is left off, then the ratsnest will be enabled:
	procedure display_ratsnest (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level);


	-- Parses a command that enables or disables
	-- a non-conductor layer (silkscreen, stopmask, assembly doc, ...).
	-- Example command: board demo display silkscreen top [on/off]
	procedure display_non_conductor (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level);


	-- Parses a command that enables or disables
	-- a conductor layer.
	-- Example command: board demo display conductors 2 [on/off]
	procedure display_conductor (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level);


	-- Parses a command that enables or disables vias.
	-- Example command: board demo display vias [on/off]
	procedure display_vias (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level);


	-- Parses a command that enables or disables
	-- a route or via restrict layer.
	-- Example command: board demo display restrict route/via 2 [on/off]
	procedure display_restrict (
		module			: in pac_generic_modules.cursor;
		cmd				: in out type_single_cmd;
		log_threshold	: in type_log_level);


end et_cp_board_display;

-- Soli Deo Gloria

-- For God so loved the world that he gave
-- his one and only Son, that whoever believes in him
-- shall not perish but have eternal life.
-- The Bible, John 3.16
