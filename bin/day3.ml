open Core

let square top_left size =
    let x, y = top_left in
    [ (x + size, y); (x, y + size); (x + size, y + size) ]

let rot_square (x, y) (x', y') =
    let dx, dy = (x' - x, y' - y) in
    [ (x + dy, y - dx); (x' + dy, y' - dx) ]

let solve1 ((size_x, size_y), points) =
    Map.fold points ~init:0 ~f:(fun ~key:(x, y) ~data:_ acc ->
        let max_size = min (size_x - x) (size_y - y) in
        let num_squares =
            List.range ~stop:`inclusive 1 max_size
            |> List.count ~f:(fun size ->
                List.for_all (square (x, y) size) ~f:(fun (x', y') -> Map.mem points (x', y')))
        in
        acc + num_squares)

let solve2 ((_, _), points) =
    let count =
        Map.fold points ~init:0 ~f:(fun ~key:(x, y) ~data:_ acc ->
            Map.fold points ~init:acc ~f:(fun ~key:(x', y') ~data:_ acc ->
                if x = x' && y = y' then
                  acc
                else
                  let ok =
                      List.for_all
                        (rot_square (x, y) (x', y'))
                        ~f:(fun (x'', y'') -> Map.mem points (x'', y''))
                  in
                  acc + Bool.to_int ok))
    in
    count / 4

let () =
    Aoc.read_to_map "day3.txt" (fun c -> Char.equal c '#') |> solve1 |> Printf.printf "P1: %d\n"

let () =
    Aoc.read_to_map "day3.txt" (fun c -> Char.equal c '#') |> solve2 |> Printf.printf "P2: %d\n"
