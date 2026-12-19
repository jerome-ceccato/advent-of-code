(* types *)
type point = {x: int; y: int};;
module PointSet = Set.Make(
  struct
    type t = point
    let compare = compare
  end
);;

let read_file file =
    In_channel.with_open_text file In_channel.input_all;;

let knot_hash circle lenghts =
    let swap circle pos last =
        let sz = Array.length circle in
        let a = circle.(pos mod sz) in
        let b = circle.(last mod sz) in
        circle.(last mod sz) <- a;
        circle.(pos mod sz) <- b in
    let rec rev_circle circle pos last =
        if pos < last then
            (swap circle pos last;
            rev_circle circle (pos + 1) (last - 1)) in
    let inner circle pos skip len =
        rev_circle circle pos (pos + len - 1);
        (pos + len + skip) mod (Array.length circle) in
    let _ = List.fold_left (fun (pos, skip) len -> (inner circle pos skip len, skip + 1)) (0, 0) lenghts in
    circle.(0) * circle.(1);;

let xor_chunks size arr =
    let starts = List.init ((Array.length arr) / size) (fun x -> x * size) in
    let xor_from pos size arr =
        let subarr = Array.sub arr (pos + 1) (size - 1) in
        Array.fold_left (lxor) arr.(pos) subarr in
    List.map (fun pos -> xor_from pos size arr) starts;;

let add_std_suffix l = l @ [17; 31; 73; 47; 23];;

let repeat_list n l =
    List.fold_left (fun res _ -> res @ l) [] (List.init n (fun _ -> 0));;

let decode_to_ints input = input
    |> String.to_seq
    |> Seq.map Char.code
    |> List.of_seq;;

let hash_string input =
    let decoded = decode_to_ints input in
    let expanded = decoded |> add_std_suffix |> repeat_list 64 in
    let sparse_hash = List.init 256 Fun.id |> Array.of_list in
    let _ = knot_hash sparse_hash expanded in
    xor_chunks 16 sparse_hash;;

let as_bit_list i =
    List.init 8 (fun a -> (i land (1 lsl a)) > 0) |> List.rev;;

let generate_map base_hash =
    List.init 128 Fun.id
    |> List.map (fun i -> Printf.sprintf "%s-%d" base_hash i)
    |> List.map hash_string
    |> List.map (fun lst -> List.concat_map as_bit_list lst);;

let count_bits disk = disk
    |> List.concat
    |> List.fold_left (fun acc b -> acc + (if b then 1 else 0)) 0;;

let regions disk =
    let points = ref PointSet.empty in
    List.iteri (fun y row -> List.iteri (fun x b -> if b then points := PointSet.add {x = x; y = y} !points) row) disk;
    let visited = ref PointSet.empty in
    let group_points p = 
        let rec find_adjacent p group =
            if PointSet.mem p !points && not (PointSet.mem p !visited) && not (PointSet.mem p group) then
                PointSet.add p group
                |> find_adjacent {x = p.x + 1; y = p.y}
                |> find_adjacent {x = p.x - 1; y = p.y}
                |> find_adjacent {x = p.x; y = p.y + 1}
                |> find_adjacent {x = p.x; y = p.y - 1}
            else
                group
        in
        let current_group = find_adjacent p PointSet.empty in
        visited := PointSet.union current_group !visited;
        if PointSet.is_empty current_group then 0 else 1
    in
    PointSet.fold (fun p acc -> acc + group_points p) !points 0;;

let disk = "input" |> read_file |> generate_map in
let bits = count_bits disk in
let region_count = regions disk in
Printf.printf "%d\n" bits;
Printf.printf "%d\n" region_count;;
