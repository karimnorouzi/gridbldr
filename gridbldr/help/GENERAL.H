
* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
* *                       GRID BUILDER 4.0                            * *
* *     If you find any bugs or have any suggestions, I would         * *
appreciate hearing about them. You can send them to me by     * *
E-mail at:                                                    * *
* *         mclaren@sciborg.uwaterloo.ca                              * *
* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *

What you now see is a Help screen. These are available for all menus and
I/O boxes.  The options listed in yellow along the bottom of the screen
can be chosen by typing the first letter of the option name or by clicking
the mouse on the option. On the bottom right corner is a small arrow.  By
clicking the mouse on this arrow you can page down through the text.  A
similar arrow in the upper right corner allows you to page up if
appropriate.  The Help option explains what keys can be used to navigate
through the help text.  You can exit the help text by clicking the mouse
on the Quit option, typing the letter 'q' or by pressing Escape.

GRID BUILDER is a menu-driven 2-D finite-element grid generator.  It has a
graphical interface for manipulating the grid and interacts with the mouse
for much of the user input.  Throughout the program there are context
sensitive help screens available which can be accessed by the F1 function
key.  The help text you are reading now is the only exception. Some
general rules are discussed below for specific components of the program.

---------------------------------------------------------------------------

MENUS

Throughout the program, you are presented with context-sensitive menus
which offer a set of options (white text on black) which are currently
available. One option will be the current default (bold yellow text on
black).  The menus normally appear in a column on the left-hand side of
the screen.  You can execute an option from the menu using one of the
following methods:

(i) Click on the option with the mouse.

(ii) Highlight it using the up and down cursor or spacebar keys and choose
    it by pressing return/enter.

(iii) Type the first letter of the option name.

(iv) Press return to execute the current default.

All menus have a corresponding help screen which can be accessed by
pressing the F1 function key.

Most menus will remain active until they are exited by pressing the Escape
key.  This is not true of the main menu, which can only be exited by
choosing the quit option.  This implies you are also exiting the program.

Some menus allow you to choose several options at the same time. Options
which are currently chosen are marked by an asterisk. You can toggle an
option on and off by clicking on it with the mouse or by highlighting it
and pressing the F2 function key.

---------------------------------------------------------------------------

TOOL MENU

The Tool menu is accessible from all regular menus by pressing the F7
function key or by clicking the right mouse button outside the currently
active menu.  It and its submenus are blue in colour, so that they can be
easily distinguished from the regular menus.  The Tool menu options are
ones which you may want to execute from various other menus.  For example,
the Zoom option is useful during grid generation or while refining the
mesh.

When you exit the main Tool menu by pressing Escape or by clicking the
right mouse button outside the Tool menu, you will be returned to the menu
from which it was called.

---------------------------------------------------------------------------

YES/NO PROMPT

Occasionally, during execution of this program, you will reach a juncture
where two options are available.  This situation is normally handled by a
yes/no prompt.  For example, say you wanted to save the current grid data
to a disk file and then entered a file name which already existed.  In
this situation a box would appear at the top of the screen asking:

File MY.GRD already exists...overwrite? yes/no

with the 'no' option highlighted.  Pressing Enter chooses the highlighted
option, in this case 'No, don't overwrite!'.  Alternatively, you can click
the mouse on the desired item, use the left/right cursor keys to highlight
the appropriate action or type 'y' for yes or 'n' for no and immediately
execute it.

---------------------------------------------------------------------------

INPUT/OUTPUT (I/O) BOXES

I/O boxes are made up of a combination of editable fields, non-editable
labels and push-buttons, which allow you to perform a variety of tasks.
For example, an I/O box allows you to modify the parameters used to plot
and position the X-axis.

Most I/O boxes are similar in appearance and usually have the following
elements in common. There is a title at the top (yellow text on red
background).  There are one or more editable fields (white text on black)
one of which may be active (bold yellow text on black).  There is usally a
label associated with each editable field (white text on blue).  There are
usually three push buttons labelled OK, HELP and QUIT (black text on cyan)
one of which may be active (yellow text on cyan).  There is a help line at
the bottom of the box (yellow text on red) which gives some information
about the currently active field.

When an I/O box is entered, the first editable field will normally be the
active one, and will usually contain a default value which can be accepted
or altered as desired.  In addition to being highlighted, a cursor will be
placed at the beginning of the field if it contains text, or at the end of
the field if it contains a number.  You can clear from the cursor position
to the start of the field by pressing the F3 function key, or from the
cursor position to the end of the field by pressing the F4 function key.
The insert key can be used to toggle between insert/overstrike modes.  The
default mode is overstrike, indicated by an underline cursor.  Insert mode
is indicated by a block cursor. The mode remains in effect even after you
leave the box.  When entering data in a field, if integer or real numbers
are expected a beep will sound if an inappropriate character is typed on
the keyboard. If the program detects any inappropriate values you will be
informed and returned to the appropriate field, where you can correct it
and try again.

You can move forward through the editable fields and push buttons using
the down arrow or tab keys. You can move backward using the up arrow or
shift-tab keys.  You can also move instantly to any field and position the
cursor by clicking the mouse in the field.

When you finish modifying the I/O box, you can either click the mouse on
the OK button, or press the Enter key if the currently active field is not
another push-button.  If you press the Enter key while another push-button
is active, it is like clicking the mouse on that push-button.

You can get more detailed help by clicking the mouse on the HELP
push-button, by pressing the F1 function key or by highlighting the HELP
push-button and pressing Enter.  Because there is a help line associated
with each input field, and because many of the input requirements are
fairly obvious, the on-line help screens accessed by this key do not
usually go into great detail, but may be useful in explaining some of the
less obvious options (eg. hardcopy output drivers).


You can exit the I/O box and abandon any changes by clicking the mouse on
the QUIT push-button, by pressing the Escape key or by highlighting the
QUIT push-button and pressing Enter.

In some cases, what appear to be editable fields are actually menus. No
cursor is displayed in a menu field. Menus are usually used for setting
numeric format or plot options.  The menu items can be cycled by clicking
the mouse on the menu item or by pressing the left/right arrow keys.  Some
menus can be popped up using the F2 function key.

Some I/O boxes also have extra push-buttons, usually used to activate the
mouse so that objects can be moved around interactively.

---------------------------------------------------------------------------

MOUSE BEHAVIOUR

Usually, when mouse interaction is required from the user, a window
appears at the top left-hand corner of the screen which contains the
current user X and Y coordinates of the mouse pointer. As the mouse moves,
the coordinates are continuously updated. The precision of the coordinates
returned by the mouse can be altered using the Tool menu option Mouse.

In all cases except the two discussed below, clicking the left mouse
button performs the current mouse function (eg. pick an element) and the
right mouse button aborts the procedure without doing anything.

The first exception is when you are defining the outer boundary of a new
grid.  In this case the right mouse button is used to define the last node
and close the outer boundary. The second exception occurs when you are
moving a node.  In this case the right mouse button can be clicked to open
an I/O box which allows you to enter exact coordinates via the keyboard
instead of by pointing the mouse.

All mouse windows have a corresponding help screen which can be accessed
by pressing the F1 function key.

*** End of file ***
