type automate = { delta : int -> char -> int; successful_exit : int; }
val advance : automate -> char -> int -> int
val did_reconised : automate -> int -> bool
val create_search_automate : string -> automate
