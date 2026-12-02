open Core

let idx = function
    | 'r' -> 0
    | 'o' -> 1
    | 'y' -> 2
    | 'g' -> 3
    | 'b' -> 4
    | 'v' -> 5
    | _ -> assert false

let color = function
    | 0 -> 'r'
    | 1 -> 'o'
    | 2 -> 'y'
    | 3 -> 'g'
    | 4 -> 'b'
    | 5 -> 'v'
    | _ -> assert false

let dist from to_ =
    let d = (idx to_ - idx from) % 6 in
    if d = 0 then 6 else d

let farthest from available =
    Array.foldi available ~init:(-1, -1) ~f:(fun idx (best, best_d) avail ->
        if avail > 0 then
          let d = dist from (color idx) in
          if d > best_d then (idx, d) else (best, best_d)
        else
          (best, best_d))
    |> fst
    |> color

let solve1 prog =
    String.fold prog ~init:('r', 0) ~f:(fun (cur, d) next -> (next, d + dist cur next)) |> snd

let solve2 prog =
    let available = [| 0; 0; 0; 0; 0; 0 |] in
    String.iter prog ~f:(fun c -> available.(idx c) <- available.(idx c) + 1);
    let d = ref 0 in
    let cur = ref 'r' in
    while Array.exists available ~f:Int.is_positive do
      let next = farthest !cur available in
      let i = idx next in
      let count = available.(i) - 1 in
      d := !d + (dist !cur next + (count * dist next next));
      (* Printf.printf "From %c to %c -- d: %d\n" !cur next (dist !cur next); *)
      (* Printf.printf "%d times %c to %c -- d: %d\n" count next next (count * dist next next); *)
      cur := next;
      available.(i) <- 0
    done;
    !d

let () = Aoc.read_to_list "day2.txt" |> List.hd_exn |> solve1 |> Printf.printf "P1: %d\n"
let () = Aoc.read_to_list "day2.txt" |> List.hd_exn |> solve2 |> Printf.printf "P2: %d\n"
