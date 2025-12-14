module [Diagram, Button, Schematics, JoltageReqs, Machine, Machines]

Diagram : List U64
Button : List U64
Schematics : List Button
JoltageReqs : List U64
Machine : { diagram : Diagram, schematics : Schematics, joltage_reqs : JoltageReqs }
Machines : List Machine
