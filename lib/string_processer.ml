open Quick_search
(* this is the file where the string processing is done*)

(*check if the char c is a dot *)
let is_dot (c:char):bool = Char.code c = 46

(*search the whole line for to detect*)
let expensive_is_line_to_keep (l:string) (qs_detector):bool =
    let n = String.length l in
    let rec for_loop (i:int) (pos:int) =
        if i = n then false 
        else 
            let npos = Quick_search.advance qs_detector l.[i] pos in 
            if Quick_search.did_reconised qs_detector npos then (true)
            else 
                for_loop (i+1) npos
    in for_loop 0 0

(*Search the least amount to know if there is an inclusion or not*)
let is_line_to_keep (l:string) (qs_detector):bool =
    let n = String.length l in
    let rec for_loop (i:int) (pos:int) =
        if i = n then false 
        else 
            let npos = Quick_search.advance qs_detector l.[i] pos in 
            if Quick_search.did_reconised qs_detector npos then (true)
            else 
                if npos = pos then false
                else for_loop (i+1) npos
    in for_loop 0 0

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
            (*make all substring in lowercase to make some detection possible for 
            langage such as Ocaml....
            *)
            let ns = String.make 1 (Char.lowercase_ascii (s.[j])) in
            get_substring (j+1) n s (acc^(ns))
        )

(*get all valid string in a line which does not trigger to_keep*)
let extract_from_string (to_keep:char->bool) (s:string):string list=
    let n = String.length s in
    let rec for_loop (i:int) (acc:string) (l:string list):string list=
        if i = n then acc::l
        else
            (
                let c = (Char.lowercase_ascii s.[i]) in
                if to_keep c then
                    for_loop (i+1) (acc^(String.make 1 c)) (l)
                else for_loop (i+1) "" (acc::l)
            )
    in (for_loop 0 "" [])

(* extract the last non-empty string with no issue for to_keep in s*)
let extract_last_string (to_keep:char->bool) (s:string):string =
    get_valid_string (extract_from_string to_keep s)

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

(* to get extensions*)
let is_char_strict x = is_char_to_keep x && (not (is_dot x))
