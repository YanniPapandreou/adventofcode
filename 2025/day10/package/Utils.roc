module [
    convert_diagram_to_binary,
    convert_binary_to_diagram,
    convert_button_to_binary,
]

import Types exposing [Diagram, Button]

convert_diagram_to_binary : Diagram -> U64
convert_diagram_to_binary = |{ on, length }|
    n = Num.to_u64(length - 1)
    on |> List.walk(0, |sum, i| sum + Num.pow_int(2, n - i))

expect
    diagram = { on: [1, 2], length: 4 }
    func_out = convert_diagram_to_binary(diagram)
    func_out == 0b0110
expect
    diagram = { on: [1, 3], length: 4 }
    func_out = convert_diagram_to_binary(diagram)
    func_out == 0b0101
expect
    diagram = { on: [1, 2], length: 3 }
    func_out = convert_diagram_to_binary(diagram)
    func_out == 0b011
expect
    diagram = { on: [], length: 4 }
    func_out = convert_diagram_to_binary(diagram)
    func_out == 0b000

convert_binary_to_diagram : U64, U8 -> Diagram
convert_binary_to_diagram = |num, length|
    List.range({ start: At 0, end: Before Num.to_u64(length) })
    |> List.reverse
    |> List.walk_with_index(
        [],
        |state, exponent, i|
            two_pow = Num.pow_int(2, exponent)
            if Num.bitwise_and(num, two_pow) > 0 then
                List.append(state, i)
            else
                state,
    )
    |> |on| { on, length }

expect
    binary = 0b0110
    func_out = convert_binary_to_diagram(binary, 4)
    func_out == { on: [1, 2], length: 4 }
expect
    binary = 0b0111
    func_out = convert_binary_to_diagram(binary, 4)
    func_out == { on: [1, 2, 3], length: 4 }

convert_button_to_binary : Button, Diagram -> U64
convert_button_to_binary = |button, diagram|
    convert_diagram_to_binary({ diagram & on: button })

expect
    button = [1, 3]
    diagram = { on: [], length: 4 }
    func_out = convert_button_to_binary(button, diagram)
    func_out == 0b0101

