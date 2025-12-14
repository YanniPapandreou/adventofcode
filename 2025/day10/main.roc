app [main!] {
    pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br",
    lib: "./package/main.roc"
}

import pf.Stdout
import lib.Parser exposing [parse_input]
import lib.BFS exposing [solve_machines]
import lib.Types exposing [Machines]
# import State exposing [press_button]
import "input" as input : Str

main! = |_args|
    machines = parse_input(input)
    answer = get_fewest_presses(machines)
    Stdout.line!("The solution is: ${Num.to_str(answer)}")

get_fewest_presses : Machines -> U64
get_fewest_presses = |machines|
    machines
    |> solve_machines
    |> List.walk(0, |sum, sol|
        when sol is
            Ok n -> sum + n
            Err NoSolution -> crash "Failed to solve a machine"
    )

