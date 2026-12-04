open! File_explorer

let main () =
    if Array.length (Sys.argv) = 1 then Printf.printf "\n No path was provided \n"
    else
        begin
            let abs_path_to_directory = Sys.argv.(1) in
            if not (Sys.is_directory abs_path_to_directory) then
                Printf.printf "\n The string provided wasn't a path to the directory"
            else  
                begin
                let t = File_explorer.create_graph abs_path_to_directory in
                File_explorer.init_connection t;
                File_explorer.export_graph t "dgm_out.txt"
                end
        end
