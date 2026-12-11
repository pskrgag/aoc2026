let string = "roygbv"

let char_to_mod c () = 
    match c with
    | 'r' -> 0
    | 'o' -> 1
    | 'y' -> 2
    | 'g' -> 3
    | 'b' -> 4
    | 'v' -> 5
    | _ -> invalid_arg "Unexpected char"

let char_to_weigth c () = 
    match c with
    | 'r' -> 0
    | 'o' -> 5
    | 'y' -> 4
    | 'g' -> 3
    | 'b' -> 2
    | 'v' -> 1
    | _ -> invalid_arg "Unexpected char"


let distance a b () =
    let raw = (b - a) mod 6 in
    if raw <= 0 then raw + 6 else raw

let step pos c () =
    let mapped = pos mod 6 in
    let mapped_c = char_to_mod c () in
    pos + (distance mapped mapped_c ())


let solve prog () =
    Printf.printf "%s\n" prog;
    String.fold_left
        (fun pos x -> step pos x ())
        0
        prog

let part1 () = 
    match In_channel.input_line stdin with
  | Some line -> solve line ()
  | None -> 0


let comparator a b = (char_to_weigth  a ()) - (char_to_weigth  b ())

let part2 () = 
    match In_channel.input_line stdin with
  | Some line -> let sorted =
    line
    |> String.to_seq
    |> List.of_seq
    |> List.sort comparator
    |> List.to_seq
    |> String.of_seq in solve sorted ()
  | None -> 0
