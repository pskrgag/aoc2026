let result vec max =
    let increment tbl key =
        let current =
            match Hashtbl.find_opt tbl key with
    | Some count -> count
    | None -> 0
        in
    Hashtbl.replace tbl key (current + 1) in

    let size = (Dynarray.length vec) in

    let scores = Hashtbl.create (Dynarray.length vec) in
    let () =
        Dynarray.iter (fun x -> increment scores x) vec in

    let buckets = Dynarray.init (size + 1) (fun _ -> Dynarray.create ()) in
    let res = Dynarray.create () in

    let () =
        Hashtbl.iter (fun num freq ->
            Dynarray.add_last (Dynarray.get buckets freq) num
    ) scores in

    Printf.printf "hello %d\n" (size);
    let () =
        if max then
            for i = Dynarray.length buckets - 1 downto 0 do
                let x = Dynarray.get buckets i in

                while not (Dynarray.is_empty x) do
                    let item = Dynarray.pop_last x in

                    if Dynarray.length res < 3 then
                        Dynarray.add_last res item
                done
            done
        else
            for i = 0 to Dynarray.length buckets - 1 do
                let x = Dynarray.get buckets i in

                while not (Dynarray.is_empty x) do
                    let item = Dynarray.pop_last x in

                    if Dynarray.length res < 3 then
                        Dynarray.add_last res item
                done
            done
    in

    res

let rec read_and_solve nums max =
    match In_channel.input_line stdin with
  | Some line ->
    Dynarray.add_last nums (Option.get (int_of_string_opt line));
    read_and_solve nums max;
  | None -> result nums max

let solve_part1 () =
    let res = read_and_solve (Dynarray.create ()) true in
    Dynarray.fold_left ( * ) 1 res

let solve_part2 () =
    let res = read_and_solve (Dynarray.create ()) false in
    Dynarray.fold_left ( * ) 1 res

