open Core

type line = {
    len : int;
    fixed : (char * int) list;
  }

let min_num_instrs line =
    Iter.int_range ~start:1 ~stop:line.len
    |> IterLabels.find_pred_exn ~f:(fun cycle_len ->
        let slots = Array.init cycle_len ~f:(Fun.const None) in
        let ok =
            List.for_all line.fixed ~f:(fun (c, idx) ->
                match slots.(idx % cycle_len) with
                | None ->
                    slots.(idx % cycle_len) <- Some c;
                    true
                | Some c' when Char.equal c c' -> true
                | Some _ -> false)
        in
        ok)

let solve1 lines =
    List.map lines ~f:(fun l ->
        String.foldi l
          ~init:{ len = String.length l; fixed = [] }
          ~f:(fun i acc c ->
            if not (Char.equal c '?') then
              { acc with fixed = (c, i) :: acc.fixed }
            else
              acc))
    |> List.sum (module Int) ~f:(fun line -> min_num_instrs line)

let () = Aoc.read_to_list "day4.txt" |> solve1 |> Printf.printf "P1: %d\n"

let () =
    Aoc.read_to_list "day4.txt"
    |> String.concat
    |> List.singleton
    |> solve1
    |> Printf.printf "P2: %d\n"
