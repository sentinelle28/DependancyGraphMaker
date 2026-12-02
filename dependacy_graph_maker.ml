Open Quick_search
type graph = int list array
type triad = {g:graph; name:string array}
let abs_path_to_directory = Sys.argv.(1)
let to_dectect = "#include"
let qs_detector = Quick_search.create_search_automate to_dectect
(*rec search for files*)
let rec get_whole_folder_list (folder:string) (rec_acc:string list):string list = 
    (*explore the folder and its subfolder to find all files that might be interessing*)
    let folder_children = Sys.readdir folder in
    let n = Array.length folder_children in 
    let rec for_loop (i:int) (for_acc:string list):string list = 
        if i = n then acc 
        else
            let new_file = folder^(folder_children.(i)) in
            for_loop (i+1) (
            if is_directory (new_file) then get_whole_folder_list new_file acc
            else  new_file::acc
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
    let n = Array.length g.graph in
    Printf.fprintf fo "digraph test {\n node[shape=point];\n    ";
    let rec print_graph_line (l:string list):unit =
        match l with [] -> Printf.fprintf fo ";\n   "
        |[t] -> Printf.fprintf fo " <%s> " t;print_graph_line []
        |t::h::q -> Printf.fprintf fo " <%s> ," t;print_graph_line (h::q)
    in 
    for i = 0 to n-1 do
        Printf.fprintf fo "%so ->" g.name.(i);
        print_graph_line g.g.(i)
    done;
    Printf.fprintf fo "}";
    close_out fo

(*worth of the line*)
let is_line_to_keep (l:string):bool =
    let n = String.length l in
    let rec for_loop (i:int) (pos:int) =
        if i = n then false 
        else 
            let npos = Quick_search.advance qs_detector l.(i) i in 
            if Quick_search.did_reconised qs_detector npos then true
            else for_loop (i+1) npos
    in for_loop 0 0

(*trim whole file to a single list*)
let get_potential_connection_list_from_file (file:string) : string list=
    let fi = open_in file in 
    let rec while_loop (l:string list):string list =
        try
            let nl = input_line fi in
            while_loop (
            if is_line_to_keep nl then 
                nl::l
            else l)
        with _-> l
    in while_loop []

(*find the first non "" string in list*)
let rec get_valid_string (l:string list):string =
    match l with []->""
    |t::q -> if String.length t > 0 then t else get_valid_string q

(*take a string list and give a new string list without to_detect element*)
let reduced_list (l:string list):string list =
    List.map (fun x-> String.trim (get_valid_string (String.rsplit_all to_dectect x))) l

(*next search in triad for the file related to it*)
