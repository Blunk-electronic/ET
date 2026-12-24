.. _board_display:

.. include:: placeholders.rst




Displaying Objects
------------------


Display Conductor Layers
^^^^^^^^^^^^^^^^^^^^^^^^

	This requires to specify the affected conductor layer.
	This example displays the conductor layer 1:

	.. code-block::

		display conductors 1


	This example displays the conductor layers 1 to 3
	and layer 6:

	.. code-block::

		display conductors [1-3,6]

	.. code-block::

		display conductors [1-3,5-10]



	Via the option [on/off] layers can also be turned
	off:

	.. code-block::

		display conductors [1-3,6] off



Display Vias
^^^^^^^^^^^^

	.. code-block::

		display vias [on/off]





Display Silkscreen
^^^^^^^^^^^^^^^^^^

	.. code-block::

		display silkscreen top [on/off]




Display Assembly Documentation
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

	.. code-block::

		display assy top [on/off]




Display Board Outline (Edges)
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

	.. code-block::

		display outline [on/off]




Display Keepout
^^^^^^^^^^^^^^^

	.. code-block::

		display keepout top [on/off]




Display Stencil (Solder Paste Opening)
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

	.. code-block::

		display stencil top [on/off]




Display Solder Stopmask
^^^^^^^^^^^^^^^^^^^^^^^

	.. code-block::

		display stopmask top [on/off]





Display Route Restrict
^^^^^^^^^^^^^^^^^^^^^^

	This example displays objects in the route restrict layer 1:

	.. code-block::

		display restrict route 1


	This example displays the route restrict layers 1 to 3
	and layer 6:

	.. code-block::

		display restrict route [1-3,6]

	.. code-block::

		display restrict route [1-3,5-10]


	Via the option [on/off] layers can also be turned
	off:

	.. code-block::

		display restrict route [1-3,6] off





Display Via Restrict
^^^^^^^^^^^^^^^^^^^^

	This example displays objects in the via restrict layer 1:

	.. code-block::

		display restrict via 1


	This example displays the via restrict layers 1 to 3
	and layer 6:

	.. code-block::

		display restrict via [1-3,6]

	.. code-block::

		display restrict via [1-3,5-10]



	Via the option [on/off] layers can also be turned
	off:

	.. code-block::

		display restrict via [1-3,6] off
		
