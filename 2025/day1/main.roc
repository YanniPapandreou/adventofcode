app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "example" as input : Str

Command : [Left U16, Right U16]

modulus : I16
modulus = 100

main! = |_args|
    commands = parse_commands(input)
    out = commands |> Result.map_ok(|coms| decode(coms, { dial: 50, counts: 0 }))
    when out is
        Ok(password) -> Stdout.line!("The password is: ${Num.to_str(password)}")
        Err _ -> Stdout.line!("Invalid input")

parse_commands : Str -> Result (List Command) [InvalidInput Str]
parse_commands = |in|
    in
    |> Str.trim()
    |> Str.split_on("\n")
    |> List.map_try(
        |com|
            when Str.to_utf8(com) is
                ['L', .. as amount] -> Ok (Left parse_amount(amount)?)
                ['R', .. as amount] -> Ok (Right parse_amount(amount)?)
                _ -> crash "this should never happen",
    )

parse_amount : List U8 -> Result U16 [InvalidInput Str]
parse_amount = |chars| Str.to_u16(Str.from_utf8_lossy(chars)) |> Result.map_err(|_| InvalidInput Str.from_utf8_lossy(chars))

decode : List Command, { dial : I16, counts : U16 } -> U16
decode = |commands, start|
    commands |> List.walk(start, update) |> .counts

update : { dial : I16, counts : U16 }, Command -> { dial : I16, counts : U16 }
update = |state, command|
    dbg { dial: state.dial, counts: state.counts, command: command }
    new_state =
        when command is
            Left n ->
                { dial: turn_dial_left(state.dial, n), counts: state.counts + count_zero_crosses(state.dial, -Num.to_i16(n)) }

            Right n ->
                { dial: turn_dial_right(state.dial, n), counts: state.counts + count_zero_crosses(state.dial, Num.to_i16(n)) }
    if new_state.dial == 0 then
        { dial: new_state.dial, counts: new_state.counts + 1 }
    else
        new_state

turn_dial_left : I16, U16 -> I16
turn_dial_left = |dial, n|
    d = (dial - Num.to_i16(n)) % modulus
    if d < 0 then d + modulus else d

turn_dial_right : I16, U16 -> I16
turn_dial_right = |dial, n|
    d = (dial + Num.to_i16(n)) % modulus
    if d < 0 then d + modulus else d

# count_zero_crosses : I16, I16 -> U16
count_zero_crosses = |start, increment|
    end = start + increment
    crossings = Num.floor(Num.to_frac(end) / Num.to_frac(modulus))
    if (start == 0) && (increment < 0) then
        crossings + 1
    else
        Num.abs(crossings)

expect
    func_out = count_zero_crosses(1, -100)
    func_out == 1
expect
    func_out = count_zero_crosses(1, -200)
    func_out == 2
expect
    func_out = count_zero_crosses(1, 99)
    func_out == 1
expect
    func_out = count_zero_crosses(0, 99)
    func_out == 0
expect
    func_out = count_zero_crosses(0, 100)
    func_out == 1
expect
    func_out = count_zero_crosses(0, -1)
    func_out == 0

expect
    func_out = update({ dial: 0, counts: 0 }, Left 1)
    func_out == { dial: 99, counts: 0 }
expect
    func_out = update({ dial: 99, counts: 0 }, Right 1)
    func_out == { dial: 0, counts: 1 }
expect
    func_out = update({ dial: 50, counts: 0 }, Right 1000)
    func_out == { dial: 50, counts: 10 }
expect
    func_out = update({ dial: 0, counts: 0 }, Right 1000)
    func_out == { dial: 0, counts: 10 }
expect
    func_out = update({ dial: 2, counts: 0 }, Left 26)
    func_out == { dial: 76, counts: 1 }
