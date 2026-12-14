open Quick_search
type graph = string list array
type triad = {g:graph; name:string array;h:(string,int) Hashtbl.t}

(* potential function to move*)

(*find the first non "" string in list*)
let rec get_valid_string (l:string list):string =
    match l with []->""
    |t::q -> if t<> "" then t else get_valid_string q

(* check if x is between min and max*)
let is_in_bound (x:int) (min:int) (max:int):bool =
    if x >= min && x<=max then true
    else false

(* this is the fonction used to know if on a given line one should keep the current caracter or not*)
let is_char_to_keep (c:char):bool =
    let b = Char.code c in
    is_in_bound b 48 57 || (*numbers*)
    is_in_bound b 65 90 ||(*capital letter*)
    is_in_bound b 97 122 || (*small letter*)
    b = 95 || (* _ *)
    b = 46 (* . *)

(*get the substring between j and n*)
let rec get_substring (j:int) (n:int) (s:string) (acc:string):string =
    if j = n then (acc)
    else
        (
            let ns = String.make 1 (s.[j]) in
            get_substring (j+1) n s (acc^ns)
        )


(* extract the last non-empty string with no issue for to_keep in s*)
let extract_last_string (to_keep:char->bool) (s:string):string =
    let n = String.length s in
    let rec for_loop (i:int) (acc:string) (l:string list):string list=
        if i = n then acc::l
        else
            (
                let c = s.[i] in
                if to_keep c then
                    for_loop (i+1) (acc^(String.make 1 c)) (l)
                else for_loop (i+1) "" (acc::l)
            )
    in get_valid_string (for_loop 0 "" [])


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
let get_potential_connection_list_from_file (file:string) (qs_detector) : string list=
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

(*detects dect and return the string without it*)
let split_string (dect:string) (l:string):string=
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
let reduced_list_of_file (l:string list) (to_dectect:string):string list =
    (*goes from to_dectect ? -> ?*)
    let lws = List.map (fun x-> 
    (String.trim (split_string to_dectect x))
    ) l in
    (*from /? -> ? *)
    List.map (fun x -> 
        extract_last_string is_char_to_keep x
    ) lws

(*This is searching in triad for the file related to s*)
let search_one_word (s:string) (t:triad) (to_add:int):unit =
    match Hashtbl.find_opt t.h s with 
        |None -> ()
        |Some(i) -> t.g.(to_add) <- (t.name.(i))::t.g.(to_add)

(* explore a file contents and detects connection*)
let create_connection_for_file (i:int) (t:triad) (qs_detector):unit=
    let first_pass = get_potential_connection_list_from_file (t.name.(i)) qs_detector in
    let second_pass = reduced_list_of_file first_pass (Quick_search.get_word qs_detector) in
    List.iter (fun x -> search_one_word x t i) second_pass

(*a graph with no connection*)
let create_graph (folder:string): triad =
    let t = create_name_tab folder in
    let n = Array.length t in
    let h = Hashtbl.create n in
    (*Get the truncated value of all files to make searching more effecient*)
    Array.iteri (fun i x ->
         let s = extract_last_string is_char_to_keep x in
         Hashtbl.add h s i) t;
    {g=Array.make n [];name = t; h = h}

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

(* init connections for all files*)
let init_connection (t:triad) (to_dectect_list:string list):unit=
    let n = Array.length t.g in
    List.iter (fun to_dectect ->
        let qs_detector = Quick_search.create_search_automate to_dectect in
        for i = 0 to n-1 do
            create_connection_for_file i t qs_detector
        done
    ) to_dectect_list
    