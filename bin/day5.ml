open Core

type button =
    | Append of int
    | Mul of int
    | Div of int
    | Replace of char * char
    | Octal
    | Del

let digit_of_char c = Char.to_int c - 48

let button_of_string s =
    match s.[1] with
    | '*' -> Mul (digit_of_char s.[2])
    | '/' -> Div (digit_of_char s.[2])
    | 'o' -> Octal
    | 'b' -> Del
    | _ ->
        if String.length s = 3 then
          Append (digit_of_char s.[1])
        else
          Replace (s.[1], s.[4])

let to_octal_repr state =
    let highest_pow = (Int.num_bits - Int.clz state + 3) / 4 in
    let rec aux x i =
        if i = 0 then
          x
        else
          (Int.pow 10 i * (x / Int.pow 8 i)) + aux (x % Int.pow 8 i) (i - 1)
    in
    aux state highest_pow

let step state b =
    match b with
    | Append x -> (state * 10) + x
    | Mul x -> state * x
    | Div x -> state / x
    | Replace (from, to_) ->
        Int.to_string state
        |> String.map ~f:(fun c -> if Char.equal c from then to_ else c)
        |> Int.of_string
    | Octal -> to_octal_repr state
    | Del -> state / 10

let solve1 line =
    let buttons = String.split line ~on:' ' |> List.map ~f:button_of_string in
    let found = Hash_set.create (module Int) in
    let rec dfs cur level =
        if level > 2 then
          ()
        else
          List.iter buttons ~f:(fun b ->
              let new_state = step cur b in
              Hash_set.add found new_state;
              dfs new_state (level + 1))
    in
    dfs 0 0;
    Hash_set.sum (module Int) found ~f:Fun.id

let solve2 line =
    let buttons = String.split line ~on:' ' |> List.map ~f:button_of_string in
    let found = Hash_set.create (module Int) in
    let rec dfs cur =
        List.iter buttons ~f:(fun b ->
            let new_state = step cur b in
            if new_state < 10000 && not (Hash_set.mem found new_state) then (
              Hash_set.add found new_state;
              dfs new_state))
    in
    dfs 0;
    Hash_set.sum (module Int) found ~f:Fun.id

let () = Aoc.read_to_list "day5.txt" |> List.hd_exn |> solve1 |> Printf.printf "P1: %d\n"
let () = Aoc.read_to_list "day5.txt" |> List.hd_exn |> solve2 |> Printf.printf "P2: %d\n"
