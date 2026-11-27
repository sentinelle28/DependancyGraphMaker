type automate = {delta:int->char->int;successful_exit:int}

let advance (a:automate) (c:char) (pos:int):int =
    a.delta pos c

let did_reconised (a:automate) (pos:int)=
    a.successful_exit = pos

let create_search_automate (word:string):automate =
    let n = String.length word in
    let delta (pos:int) (c:char):int = 
        if word.(pos) = c then pos+1
        else 0
    in {delta = delta; successful_exit = n}

