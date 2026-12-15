
open SrcLibrary.File_explorer

let default_to_detect_list = ["#include"]

let main () =
    (*check if there is an arg*)
    if Array.length (Sys.argv) = 1 then Printf.printf "\n No path was provided \n"
    else
        (*check if the arg is a directory*)
        begin
            let abs_path_to_directory = Sys.argv.(1) in
            if not (Sys.is_directory abs_path_to_directory) then
                Printf.printf "\n The string provided wasn't a path to the directory"
            else  
                begin
                let t = SrcLibrary.File_explorer.create_graph abs_path_to_directory in
                SrcLibrary.File_explorer.init_connection t default_to_detect_list;
                SrcLibrary.File_explorer.export_graph t "dgm_out.txt"
                end
        end

let () = main ()