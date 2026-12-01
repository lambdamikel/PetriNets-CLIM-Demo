# PetriNets-CLIM-Demo

#### Project Page: [www.michael-wessel.info/software.html](https://www.michael-wessel.info/software.html#petri-net-editor-and-simulator)

A simple Petri Net editor and simulator written in Common Lisp using
CLIM (Common Lisp Interface Manager) for its GUI.

## About 

This was written in 2003 for a one [hour presentation / lecture about
CLIM](./clim.pdf) taught by the author to CS students at the
University of Hamburg. The [simple CLIM Petri Net editor & simulator
in this repository](./src/petri4.lisp) was used as a running example
in the lecture. It still compiles with LispWorks 6.1 CLIM.

## Linux / Motif CLIM 

![Linux 1](pics/petrinet.png)

![Linux 2](pics/petrinet2.png)


## Windows CLIM 

![Windows 1](pics/windows-1.png)

![Windows 2](pics/windows-2.png)

![Windows 2](pics/windows-3.png) 

## Symbolics Lisp Machine (Genera 8.3), 2026

![The Petri net editor on Genera 8.3, after Activate Transition; the command pane lists the commands](pics/genera-1.png)

[`src/petri-genera.lisp`](./src/petri-genera.lisp) is the editor for a
Symbolics Lisp machine running Genera 8.3 and its CLIM 2.0, tested on the
[Symbolics XL1200 core](https://github.com/MiSTer-devel/Symbolics-XL1200_MiSTer)
for the MiSTer FPGA. The Genera-only parts are behind `#+genera`, so it still
compiles with the other CLIMs. What changed from `petri4.lisp`:

- The drawing methods set ink and line thickness with a small
  `with-object-drawing-options` macro, instead of an `:around` method that called
  `call-next-method` inside `with-drawing-options`: Genera's CLOS doesn't allow
  `call-next-method` in the function that `with-drawing-options` makes of its body.
- `change-class` first, then `reinitialize-instance` with the initargs.
- `:redisplay-after-commands` isn't a pane option in Genera's CLIM 2.0.
- Genera's CLIM 2.0 sizes the panes by their `:height` and `:max-height`, not by
  the fractions in the layout. The Genera layout gives the button row, the slider,
  the scaling factor and the command pane fixed heights, as in the LispWorks
  version, and the drawing pane gets the rest. Genera's own mouse documentation
  line at the bottom of the screen replaces the pointer documentation pane. The
  push buttons stay at their natural size; Genera's CLIM doesn't stretch them.
- Menu dividers are blank lines, because Genera's CLIM shows a divider's string as
  a menu item.
- No automatic start: the editor is a Genera activity on Select Y.

To run it, copy the file to the machine as text (FTP in ASCII mode, so that the line
ends become Genera's Return character), for example

    curl -B --crlf -u lisp-machine:x -T src/petri-genera.lisp "ftp://<address>/%3Elispm%3Epetri-genera.lisp"

then `Compile File >lispm>petri-genera.lisp` and `Load File >lispm>petri-genera.ibin`
in a Lisp Listener, and press Select Y. Red and blue come out as patterns on the
black and white console.

![Right-clicking an object gives a menu of the commands that apply to it, here for the transition](pics/genera-2.png)

*Right-clicking an object gives a menu of the commands that apply to it, here for the transition.*

![The source in a Dynamic Lisp Listener, at the frame definition with its Genera pane sizes](pics/genera-3.png)

*The source in a Dynamic Lisp Listener, at the frame definition with its Genera pane sizes.*

![The source in Symbolics Concordia, Genera's documentation editor, which is built on Zmacs](pics/genera-4.png)

*The source in Symbolics Concordia, Genera's documentation editor, which is built on Zmacs.*

![Document Examiner showing Genera's own documentation: Figure 2 of "Genera – A Short Conceptual Tour", on Genera's open, layered architecture](pics/genera-5.png)

*Genera's own documentation in Document Examiner: Figure 2 of "Genera – A Short Conceptual Tour", on Genera's open, layered architecture.*

The port was done with Claude Code (Claude Opus 5.5), together with the
[GenEd](https://github.com/lambdamikel/GenEd) port.
