module []

import Types exposing [Machine, Diagram, Button]
import Utils exposing [convert_diagram_to_binary, convert_binary_to_diagram, convert_button_to_binary]

press_button : Diagram, Button -> Diagram
press_button = |diagram, button|
    diagram_binary = convert_diagram_to_binary(diagram)
    button_binary = convert_button_to_binary(button, diagram)
    diagram_binary
    |> Num.bitwise_xor(button_binary)
    |> convert_binary_to_diagram(diagram.length)

expect
    initial_diagram = { on: [], length: 4 }
    final_diagram = initial_diagram |> press_button([2, 3]) |> press_button([1, 3])
    final_diagram == { on: [1, 2], length: 4 }


