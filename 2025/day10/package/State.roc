module [press_button]

import Types exposing [Diagram, Button]
import Utils exposing [sym_diff]

press_button : Diagram, Button -> Diagram
press_button = |diagram, button|
    sym_diff(Set.from_list(diagram), Set.from_list(button)) |> Set.to_list |> List.sort_asc

expect
    initial_diagram = []
    final_diagram = initial_diagram |> press_button([2, 3]) |> press_button([1, 3])
    final_diagram == [1, 2]
