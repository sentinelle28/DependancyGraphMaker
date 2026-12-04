type graph = string list array
type triad = { g : graph; name : string array; }
val to_dectect : string
val qs_detector : Quick_search.automate
val get_whole_folder_list : string -> string list -> string list
val create_name_tab : string -> string array
val create_graph : string -> triad
val export_graph : triad -> string -> unit
val is_line_to_keep : string -> Quick_search.automate -> bool
val get_potential_connection_list_from_file : string -> string list
val get_valid_string : string list -> string
val split_string : string -> string -> string
val reduced_list_of_file : string list -> string list
val search_one_word : string -> triad -> int -> unit
val create_connection_for_file : int -> triad -> unit
val init_connection : triad -> unit
