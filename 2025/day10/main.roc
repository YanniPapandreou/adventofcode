app [main!] {
    pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br",
    lib: "./package/main.roc"
}

import pf.Stdout
import lib.Parser exposing [parse_input]
# import State exposing [press_button]
import "example" as input : Str

main! = |_args|
    machines = parse_input(input)
    dbg machines
    Stdout.line!("Input is:\n${input}")
