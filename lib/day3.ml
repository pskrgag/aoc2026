let is_tree input i j = 
    let n = Dynarray.length input - 1 in
    let m = String.length (Dynarray.get input 0) - 1 in

    if i > n || j > m || i < 0 || j < 0 then
        false
    else
        (String.get (Dynarray.get input i) j) = '#'


let part1_solve input =
    let n = Dynarray.length input - 1 in
    let m = String.length (Dynarray.get input 0) - 1 in
    let count = ref 0 in

    for i = 0 to n do
        for j = 0 to m do
            let current = String.get (Dynarray.get input i) j in

            if current = '#' then
                for k = 0 to j - 1 do
                    let candidate = String.get (Dynarray.get input i) k in

                    if candidate = '#' then
                        let distance = j - k in

                        if is_tree input (i + distance) k && is_tree input (i + distance) j then
                            incr count
                done

        done;
    done;
    !count

let count_trees_at input ii jj =
    let m = String.length (Dynarray.get input 0) - 1 in
    let count = ref 0 in

    for i = 0 to ii do
        for j = 0 to m do
            let current = String.get (Dynarray.get input i) j in
            let skip = i = ii && j >= jj in

            if current = '#' && not skip then
                let diff_i = ii - i in
                let diff_j = jj - j in

                let next1_i = i - diff_j in
                let next1_j = j + diff_i in

                let next2_i = next1_i + diff_i in
                let next2_j = next1_j + diff_j in

                if is_tree input next1_i next1_j && is_tree input next2_i next2_j then
                    incr count;
        done;
    done;
    !count



let part2_solve input =
    let n = Dynarray.length input - 1 in
    let m = String.length (Dynarray.get input 0) - 1 in
    let count = ref 0 in

    for i = 0 to n do
        for j = 0 to m do
            let current = String.get (Dynarray.get input i) j in

            if current = '#' then
                let cnt = count_trees_at input i j in
                count := !count + cnt

        done;
    done;
    !count / 2

let rec part_read fn input () = 
    match In_channel.input_line stdin with
  | Some line ->
        Dynarray.add_last input line;
        part_read fn input ()
  | None -> fn input

let part1 () = (Dynarray.create () |> part_read part1_solve) ()
let part2 () = (Dynarray.create () |> part_read part2_solve) ()
