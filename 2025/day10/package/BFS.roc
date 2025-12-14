module [solve_machines]

import Types exposing [Machines, Machine, Diagram, Button]
import Utils exposing [convert_diagram_to_binary, convert_binary_to_diagram, convert_button_to_binary]

Queue : List ({ state : Diagram, steps : U64 })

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

solve_machine : Machine -> Result U64 [NoSolution]
solve_machine = |{ diagram: goal, schematics: buttons, joltage_reqs: _ }|
    initial = { on: [], length: goal.length }
    queue = [{ state: initial, steps: 0 }]
    visited = Set.from_list([initial])
    bfs(queue, visited, goal, buttons)

bfs : Queue, Set Diagram, Diagram, List Button -> Result U64 [NoSolution]
bfs = |queue, visited, target, buttons|
    when queue is
        [] -> Err NoSolution
        [{ state, steps }, ..] if state == target -> Ok steps
        [{ state, steps }, .. as rest] ->
            { q: new_queue, vis: new_visited } =
                buttons
                |> List.walk(
                    { q: rest, vis: visited },
                    |algo_state, button|
                        next_state = press_button(state, button)
                        if !Set.contains(algo_state.vis, next_state) then
                            { q: List.append(algo_state.q, { state: next_state, steps: steps + 1 }), vis: Set.insert(algo_state.vis, next_state) }
                        else
                            { q: algo_state.q, vis: algo_state.vis }
                )
            bfs(new_queue, new_visited, target, buttons)

solve_machines : Machines -> List (Result U64 [NoSolution])
solve_machines = |machines|
    machines |> List.map(solve_machine)
