open SrcLibrary.File_explorer

let get_elt_to_detect ():string list =
    let input = Sys.argv.(2) in
    if Sys.file_exists input then
        let fi = open_in input  in
        let rec while_loop (l:string list):string list =
            try
                let s = input_line fi in
                while_loop ((String.trim s)::l)
            with _ -> l
        in
        let res = while_loop [] in 
        close_in fi;res 
    else (
        print_string "Please provide a valid file of inclusion\n";
        []
    )

let main () =
    (*check if there is an arg*)
    if Array.length (Sys.argv) = 1 then print_string "\n No path was provided \n"
    else
        (*check if the arg is a directory*)
        begin
            let abs_path_to_directory = Sys.argv.(1) in
            if not (Sys.is_directory abs_path_to_directory) then
                Printf.printf "\n The string provided wasn't a path to the directory"
            else  
                begin
                if Array.length (Sys.argv) = 1 then print_string "\n No include files where specified\n"
                else
                    (
                    let default_to_detect_list = get_elt_to_detect () in
                    if default_to_detect_list <> [] then
                    (    let t = SrcLibrary.File_explorer.create_graph abs_path_to_directory in
                        SrcLibrary.File_explorer.init_connection t default_to_detect_list;
                        SrcLibrary.File_explorer.export_graph t "dgm_out.txt")
                    
                    )
                end
        end

let () = main ()