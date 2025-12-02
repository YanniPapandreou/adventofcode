app [main!] { pf: platform "https://github.com/roc-lang/basic-cli/releases/download/0.20.0/X73hGh05nNTkDHU06FHC0YfFaQB1pimX7gncRcao5mU.tar.br" }

import pf.Stdout
import "input" as input : Str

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
    { step, n_steps } =
        when command is
            Left n -> { step: -1, n_steps: n }
            Right n -> { step: 1, n_steps: n }
    helper = |d, steps_left, c|
        if steps_left == 0 then
            { dial: d, counts: c }
        else
            d_ = (d + step) % modulus
            c_ = if d_ == 0 then c + 1 else c
            helper(d_, steps_left - 1, c_)
    helper(state.dial, n_steps, state.counts)

# turn_dial_left : I16, U16 -> I16
# turn_dial_left = |dial, n|
#     d = (dial - Num.to_i16(n)) % modulus
#     if d < 0 then d + modulus else d
#
# turn_dial_right : I16, U16 -> I16
# turn_dial_right = |dial, n|
#     d = (dial + Num.to_i16(n)) % modulus
#     if d < 0 then d + modulus else d
