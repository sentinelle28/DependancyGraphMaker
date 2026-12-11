open Quick_search
let to_dectect = "#include"
let qs_detector = Quick_search.create_search_automate to_dectect
type graph = string list array
type triad = {g:graph; name:string array}

(*rec search for files*)
let rec get_whole_folder_list (folder:string) (rec_acc:string list):string list = 
    (*explore the folder and its subfolder to find all files that might be interessing*)
    let folder_children = Sys.readdir folder in
    let n = Array.length folder_children in 
    let rec for_loop (i:int) (for_acc:string list):string list = 
        if i = n then for_acc 
        else
            let new_file = folder^"/"^(folder_children.(i)) in
            for_loop (i+1) (
            if Sys.is_directory (new_file) then get_whole_folder_list new_file for_acc
            else  new_file::for_acc
            )
    in for_loop 0 rec_acc

(*get tab of all files*)
let create_name_tab (folder:string):string array=
    let name_list = get_whole_folder_list folder [] in
    Array.of_list name_list

(*a graph with no connection*)
let create_graph (folder:string): triad =
    let t = create_name_tab folder in
    let n = Array.length t in
    {g=Array.make n [];name = t}

(*export to dot format*)
let export_graph (g:triad) (export_file_name:string):unit=
    let fo = open_out export_file_name in 
    let n = Array.length g.g in
    Printf.fprintf fo "digraph test {\n node[shape=point];\n    ";
    let rec print_graph_line (l:string list):unit =
        match l with [] -> Printf.fprintf fo ";\n   "
        |[t] -> Printf.fprintf fo " <%s> " t;print_graph_line [] (*html banner case when it is the last one so no ,*)
        |t::h::q -> Printf.fprintf fo " <%s> ," t;print_graph_line (h::q)
    in 
    for i = 0 to n-1 do
        (*print only file which have connections*)
        if g.g.(i) <> [] then(
            Printf.fprintf fo "<%s> ->" g.name.(i);
            print_graph_line g.g.(i)
        )
    done;
    Printf.fprintf fo "\n}";
    close_out fo

(*worth of the line*)
let is_line_to_keep (l:string) (qs_detector):bool =
    let n = String.length l in
    let rec for_loop (i:int) (pos:int) =
        if i = n then false 
        else 
            let npos = Quick_search.advance qs_detector l.[i] pos in 
            if Quick_search.did_reconised qs_detector npos then (true)
            else for_loop (i+1) npos
    in for_loop 0 0

(*trim whole file to a single list*)
let get_potential_connection_list_from_file (file:string) : string list=
    let fi = open_in file in 
    let rec while_loop (l:string list):string list =
        try
            let nl = input_line fi in
            while_loop (
            if is_line_to_keep nl qs_detector then 
                nl::l
            else l)
        with _-> l
    in 
    let resl = while_loop [] in 
    close_in fi;
    resl

(*find the first non "" string in list*)
let rec get_valid_string (l:string list):string =
    match l with []->""
    |t::q -> if String.length t > 0 then t else get_valid_string q

let rec get_substring (j:int) (n:int) (s:string) (acc:string):string =
    if j = n then acc
    else
        (
            let ns = String.make 1 (s.[j]) in
            get_substring (j+1) n s (acc^ns)
        )

let split_string (dect) (l:string):string=
    let qs_detector = Quick_search.create_search_automate dect in
    let n = String.length l in
    let rec for_loop (i:int) (pos:int) =
        if i = n then (l)
        else (
            let npos = Quick_search.advance qs_detector l.[i] pos in 
            if Quick_search.did_reconised qs_detector npos then (
                (*copy new string*)
                get_substring (i+1) n l ""
                )
            else ( 
                for_loop (i+1) npos
                )
        )
    in for_loop 0 0
    
(*take a string list and return a new list which contains only files names*)
(*needs to remove everything which isn't a . or a letter *)
let reduced_list_of_file (l:string list):string list =
    (*goes from to_dectect ? -> ?*)
    let lws = List.map (fun x-> 
    (String.trim (split_string to_dectect x))
    ) l in
    (*from /? -> ? *)
    List.map (fun x-> split_string to_dectect x
    ) lws

(*next search in triad for the file related to s*)

let search_one_word (s:string) (t:triad) (to_add:int):unit =
    let n = Array.length t.g in
    let temp_auto = Quick_search.create_search_automate s in
    let rec for_loop (i:int):unit =
        if i = n then ()
        else
            (* we are going to try to search for the best partial match*)
            if is_line_to_keep (t.name.(i)) (temp_auto) then 
                t.g.(to_add) <- (t.name.(i))::t.g.(to_add)
            else for_loop (i+1)
    in for_loop 0

let create_connection_for_file (i:int) (t:triad):unit=
    let first_pass = get_potential_connection_list_from_file (t.name.(i)) in
    let second_pass = reduced_list_of_file first_pass in
    List.iter (fun x-> search_one_word x t i) second_pass

let init_connection (t:triad):unit=
    let n = Array.length t.g in
    for i = 0 to n-1 do
        create_connection_for_file i t
    done