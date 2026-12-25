# SYSTEM ET
## An ECAD-Tool for Complex Schematics and PCB-Layouts

SYSTEM ET is an ECAD tool for complex schematics and PCB layouts, built for agile hardware development. Its human- and machine-readable, text-based design and device-model files are optimized for version control with Git, so designs can be reviewed, diffed, and evolved like software.

True hierarchical, modular design is central: submodules are instantiated by reference, interfaces at module boundaries are defined by so-called netchangers, and rig configurations describe module instances and board-to-board connections across a complete system. ET is highly scripting capable — everything available through the GUI must also be possible from the command line or a script — and runs natively on Linux under the GPL-3.0 license. The GUI is currently under construction; feedback and collaboration are welcome.

Want to try it? Install ET with Alire (see [Installation](#installation) below), then work through the training examples linked further down.

### The Idea behind
- Most ECAD tools do not allow opening, checking and editing of multiple designs simultaneously.
- We need real hierarchic and modular designs.
- We need a text based, machine and human readable format for design files.
- Design checks provided by common ECAD tools are way too superficial and trivial.
- Style guides must be checked against.
- The tool must be highly scripting capable (Everything that can be done via the GUI must also be possible via commandline or script.).
- We want to do agile hardware development which requires the features mentioned above.
- The tool must be open sourced.
- Currently the GUI is under construction.
- Your feedback and collaboration is highly welcome !

### Outstanding Features
- native Linux support
- ASCII / text based design and device model files - optimized for version control with GIT
- human readable and editable design and model files
- multi-schematic/board/layout support
- true hierarchic and modular design with interfaces (so called Netchangers) at the module boundaries
  (see <http://www.blunk-electronic.de/pub/agile-hw/netchangers_en.pdf> for details)
- submodules instantiated in parent module by reference
- extensive design rule checking (device prefixes, purpose of user-interactive devices, partcodes, pinout of board-to-board connections ...)
- interfacing with system modeling tools

### Examples of design and component models
- A module file (containing schematic and layout stuff) looks like 
this <https://github.com/Blunk-electronic/ET_training/blob/master/demo/heater_driver.mod>
- An example script file can be seen here 
 <https://github.com/Blunk-electronic/ET_training/blob/master/demo/test_device_commands.scr>
- There is a strict separation between symbol, package/footprint and device:
- Device model <https://github.com/Blunk-electronic/ET_component_library/blob/master/devices/active/logic/7400_ext.dev>
- Symbol model <https://github.com/Blunk-electronic/ET_component_library/blob/master/symbols/logic/NAND.sym>
- Package model <https://github.com/Blunk-electronic/ET_component_library/blob/master/packages/S_SO14.pac>
- A so called rig-configuration that describes module instances and board-to-board connections
 <https://github.com/Blunk-electronic/ET_training/blob/master/demo/demo.rig>

<!--### Example of an ERC configuration file
- See this example <https://github.com/Blunk-electronic/ET/blob/master/examples/conf.txt>-->


### Demo Project
A dummy project to test the code and to show features can be found in the
repository at <https://github.com/Blunk-electronic/ET_training>. You should clone 
it in a test directory like:

```sh
cd tmp
git clone git@github.com:Blunk-electronic/ET_training.git
```

Parallel to to the demo project you need the component libraries:

```sh
git clone git@github.com:Blunk-electronic/ET_component_library.git
```

Finally you shuld have these two directories:
```sh
ls
ET_component_library  ET_training
```

Now change in to the demo project:
```sh
cd ET_training
```

Start ET along with the demo project:
```sh
et --open-project demo
```

The directory you are currently in contains some other test projects
which are currently not used.

Now you should see the schematic editor and the layout editor window with a
useless dummy project.

![demo_schematic](img/et_demo_schematic.png)

![demo_board](img/et_demo_board.png)

For debugging the log level can be specified:
```sh
et --open-project demo --log-level 5
```

The debug and messages log can be found in file ET/reports/messages.log.
The greater the log level, the more messages will the log file contain.

Useful for testing is the feature to execute a script right away on opening
the project like:

```sh
et --open-project demo --log-level 4 --script demo/test_schematic_group.scr 
```



### Documentation

User Manual <http://www.blunk-electronic.de/ET/pdf/caesystemet.pdf>

Documentation uses [Sphinx](https://www.sphinx-doc.org).
The required Python dependencies can be installed using [uv](https://docs.astral.sh/uv/):

```sh
uv sync
```

and built with:

```sh
cd doc
uv run make html
```

For those interested in the basic mechanisms of the canvas engine, a textbook is available
at <http://www.blunk-electronic.de/en/index.html>. It can be downloaded for free here:
- German: <http://www.blunk-electronic.de/pub/buecher/canvas/2025-02-24_canvas_de.pdf>
- English: <http://www.blunk-electronic.de/pub/buecher/canvas/2025-06-04_canvas_en.pdf>



### Installation
Since there is Alire <https://alire.ada.dev/> - provided by AdaCore -
the installation has become a lot easier:

- Install Alire as described at <https://alire.ada.dev/docs/>.
  It is really a simple procedure (download, unzip and copy the binary file alr to
  a directory where your operating system searches for executable files).
- Clone System ET.
- Change into the root directory ET.
- Run this command:

```sh
$ alr build
```

- The build process cares for everything required (GtkAda, GprBuild, ...).
- The outcome is the binary executable file ET in $HOME/bin (where other executables usually live).
- Please let me know if anything fails so that I can improve the install process.



#### Known Issues
- Currently the build process aborts with the error message:

```sh
gtkada-canvas_view.ads:592:32: error: implicit conversion of anonymous access parameter not allowed
gtkada-canvas_view.ads:2030:32: error: implicit conversion of anonymous access parameter not allowed 
```

Fix:

- With a text editor open the file
$HOME/.local/share/alire/builds/gtkada_xxx/xxxxxxxxx/src/gtkada-canvas_view.ads

- Go to lines 592 and 2030 and change the lines from 

`
return Abstract_Item is (Self); 
`

to

`
return Abstract_Item is (Abstract_Item (Self));
`

- Save the file and start the build process anew.



#### Why Ada ??
- The only programming language that provides a robust and strong typing system is Ada.
- Objects and structures within a schematic, library and board layout are very very complex things and require sound modeling.
- If saftey/mission critical and military applications use Ada, then is must be good for an advanced ECAD system as well.
- Ada is defined by ISO/IEC 8652:2012 and MIL-STD-1815
- Ada is beautiful :-)

### Roadmap and required Contribution
Your help is appreciated and is highly welcome !
For most of the issues below a separate issue exists on the GitHub page.
All code must be written in Ada for the reasons mentioned above.

#### Major Construction Sites
- graphical editors for symbol, package/footprint and device models
- CAM processor
- export PDF, PNG, ...
- import and append native ET modules to current active module
- import EAGLE and KiCad projects and component libraries
- realization of true hierarchical design
- net converter checks connector pinouts of modules

#### Miscellaneous
- zero-Ohms resistors
- accessories of components (screws, washers, clamps, ...)
- web browser support so that ET can be operated on every operating system
- a nice web site for the project

