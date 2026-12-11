.. _board_vias:

.. include:: placeholders.rst



Vias
----

Setting the Drill Size
^^^^^^^^^^^^^^^^^^^^^^

	This example sets the drill size (diameter)
	of vias to 0.6mm:
	
	.. code-block::
	
		set via drill 0.6


		
Setting the Restring
^^^^^^^^^^^^^^^^^^^^

	This example sets the width of the
	restring in inner signal layers to 0.25mm:
	
	.. code-block::
	
		set via restring inner 0.25


	This example sets the width of the
	restring in outer signal layers to 0.2mm:
	
	.. code-block::
	
		set via restring outer 0.2

		
		

		
Placing Vias
^^^^^^^^^^^^

	|VNS| p v
	
	.. code-block::

		place via [net name]


	This example places a through-via connected
	with net GND at x/y position 50/20:
	
	.. code-block::
	
		place via GND 50 20


	This example places a blind-via connected
	with net GND at x/y position 50/20.
	The via is drilled from top down to inner layer 3:
	
	.. code-block::
	
		place via GND 50 20 blind top 3


	This example places a blind-via connected
	with net GND at x/y position 50/20.
	The via is drilled from bottom up to inner layer 15:
	
	.. code-block::
	
		place via GND 50 20 blind bottom 15
		
		
	This example places a buried-via connected
	with net GND at x/y position 50/20.
	The via connects the inner layers from 5 to 8:
	
	.. code-block::
	
		place via GND 50 20 buried 5 8

		
		
		
Moving Vias
^^^^^^^^^^^

	.. code-block::

		move via

	|VNS| m v

	This example moves a the via that is at
	x/y location 40/11 in the catch zone of 2mmm
	by an offset of 0/1.
	Only the first via that has been found in the
	specified zone will be moved.


	.. code-block::

		move via 40 11 2 relative 0 1


	This example moves a the via that is at
	x/y location 40/11 in the catch zone of 2mmm
	to a destination 41/10:

	.. code-block::

		move via 40 11 2 absolute 41 10



Copying a Via
^^^^^^^^^^^^^

	If a via is copied, then another via
	belonging to the same net is created.
	
	.. code-block::

		copy via

	|VNS| c v


	The first via that has been found at the given
	place in the given catch zone is copied (similar
	to moving a via).
	This example creates a copy of a via
	and places the copy by 0/1 away from the
	original via:

	.. code-block::

		copy via 40 11 2 relative 0 1

	This example creates a copy at position
	41/10:

	.. code-block::

		copy via 40 11 2 absolute 41 10




	
Deleting Vias
^^^^^^^^^^^^^

	.. code-block::

		delete via

	|VNS| del v


	This example deletes a via that is at
	x/y location 40/11 in the catch zone of 2mmm.
	Only the first via that has been found in the
	specified zone will be deleted.

	.. code-block::

		delete via 40 11 2
