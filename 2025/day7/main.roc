app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "input" as input : Str

Row : List U8
Manifold : List Row
State : { sequence : List U64, total : U64 }
QuantumState : List U64

main! = |_args|
    final_state = quantum_simulate(input)
    total = List.sum(final_state)
    Stdout.line!("Total is: ${Num.to_str(total)}")

split_lines : Str -> List Str
split_lines = |s| s |> Str.trim |> Str.split_on("\n")

parse : Str -> Manifold
parse = |in|
    lines = split_lines(in)
    lines |> List.map(Str.to_utf8)

update : State, Row -> State
update = |start_state, row|
    row
    |> List.walk_with_index(
        start_state,
        |state, char, i|
            current =
                when List.get(state.sequence, i) is
                    Ok status -> status
                    Err _ -> crash "Invalid index ${Num.to_str(i)}"
            when char is
                'S' -> { sequence: List.set(state.sequence, i, 1), total: state.total }
                '.' -> state
                '^' if current == 1 ->
                    prev =
                        when List.get(state.sequence, i - 1) is
                            Ok _ -> 1
                            Err _ -> crash "Invalid index ${Num.to_str(i - 1)}"
                    next =
                        when List.get(state.sequence, i + 1) is
                            Ok _ -> 1
                            Err _ -> crash "Invalid index ${Num.to_str(i + 1)}"
                    sequence = state.sequence |> List.set(i - 1, prev) |> List.set(i, 0) |> List.set(i + 1, next)
                    { sequence, total: state.total + 1 }

                '^' -> state
                _ -> crash "Invalid character ${Str.from_utf8_lossy([char])}",
    )

expect
    func_out = update({ sequence: [0, 0, 0, 0, 0], total: 0 }, ['.', '.', 'S', '.', '.'])
    func_out == { sequence: [0, 0, 1, 0, 0], total: 0 }
expect
    func_out = update({ sequence: [0, 0, 1, 0, 0], total: 0 }, ['.', '.', '.', '.', '.'])
    func_out == { sequence: [0, 0, 1, 0, 0], total: 0 }
expect
    func_out = update({ sequence: [0, 0, 1, 0, 0], total: 0 }, ['.', '.', '^', '.', '.'])
    func_out == { sequence: [0, 1, 0, 1, 0], total: 1 }
expect
    func_out = update({ sequence: [0, 0, 1, 0, 0], total: 0 }, ['.', '^', '.', '.', '.'])
    func_out == { sequence: [0, 0, 1, 0, 0], total: 0 }

simulate : Str -> State
simulate = |in|
    manifold = parse(in)
    when manifold is
        [] -> crash "Empty manifold"
        [[]] -> crash "Empty manifold"
        [row, ..] ->
            n = List.len(row)
            start_state = { sequence: List.repeat(0, n), total: 0 }
            manifold |> List.walk(start_state, update)

quantum_update : QuantumState, Row -> QuantumState
quantum_update = |start_state, row|
    row
    |> List.walk_with_index(
        start_state,
        |state, char, i|
            current =
                when List.get(state, i) is
                    Ok status -> status
                    Err _ -> crash "Invalid index ${Num.to_str(i)}"
            when char is
                'S' -> List.set(state, i, 1)
                '.' -> state
                '^' if current > 0 ->
                    prev =
                        when List.get(state, i - 1) is
                            Ok s -> s
                            Err _ -> crash "Invalid index ${Num.to_str(i - 1)}"
                    next =
                        when List.get(state, i + 1) is
                            Ok s -> s
                            Err _ -> crash "Invalid index ${Num.to_str(i + 1)}"
                    state |> List.set(i - 1, current + prev) |> List.set(i, 0) |> List.set(i + 1, current + next)

                '^' -> state
                _ -> crash "Invalid character ${Str.from_utf8_lossy([char])}",
    )

expect
    func_out = quantum_update([0, 0, 0, 0, 0], ['.', '.', 'S', '.', '.'])
    func_out == [0, 0, 1, 0, 0]
expect
    func_out = quantum_update([0, 1, 10, 2, 0], ['.', '.', '^', '.', '.'])
    func_out == [0, 11, 0, 12, 0]

quantum_simulate : Str -> QuantumState
quantum_simulate = |in|
    manifold = parse(in)
    when manifold is
        [] -> crash "Empty manifold"
        [[]] -> crash "Empty manifold"
        [row, ..] ->
            n = List.len(row)
            start_state = List.repeat(0, n)
            manifold |> List.walk(start_state, quantum_update)
