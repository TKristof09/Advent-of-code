open Core

let solve1 l =
    let (id1, _), (id2, _), (id3, _) =
        List.fold l ~init:Int.Map.empty ~f:(fun acc id ->
            Map.update acc id ~f:(function
              | None -> 1
              | Some n -> n + 1))
        |> Map.fold
             ~init:((-1, 0), (-1, 0), (-1, 0))
             ~f:(fun ~key ~data ((id1, v1), (id2, v2), (id3, v3)) ->
               if data > v1 then
                 ((key, data), (id1, v1), (id2, v2))
               else if data > v2 then
                 ((id1, v1), (key, data), (id2, v2))
               else if data > v3 then
                 ((id1, v1), (id2, v2), (key, data))
               else
                 ((id1, v1), (id2, v2), (id3, v3)))
    in
    id1 * id2 * id3

let solve2 l =
    let (id1, _), (id2, _), (id3, _) =
        List.fold l ~init:Int.Map.empty ~f:(fun acc id ->
            Map.update acc id ~f:(function
              | None -> 1
              | Some n -> n + 1))
        |> Map.fold
             ~init:((-1, Int.max_value), (-1, Int.max_value), (-1, Int.max_value))
             ~f:(fun ~key ~data ((id1, v1), (id2, v2), (id3, v3)) ->
               if data < v1 then
                 ((key, data), (id1, v1), (id2, v2))
               else if data < v2 then
                 ((id1, v1), (key, data), (id2, v2))
               else if data < v3 then
                 ((id1, v1), (id2, v2), (key, data))
               else
                 ((id1, v1), (id2, v2), (id3, v3)))
    in
    id1 * id2 * id3

let () =
    Aoc.read_to_list "day1.txt" |> List.map ~f:Int.of_string |> solve1 |> Printf.printf "P1: %d\n"

let () =
    Aoc.read_to_list "day1.txt" |> List.map ~f:Int.of_string |> solve2 |> Printf.printf "P2: %d\n"
