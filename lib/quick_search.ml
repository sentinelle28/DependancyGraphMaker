type automate = {word:string;successful_exit:int}

let delta (pos:int) (c:char) (a:automate):int = 
    if a.word.[pos] = c then pos+1
    else 0

let advance (a:automate) (c:char) (pos:int):int =
    delta pos c a

let did_reconised (a:automate) (pos:int)=
    a.successful_exit = pos

let create_search_automate (word:string):automate =
    let n = String.length word in
    {word = word; successful_exit = n}

let get_word (a:automate):string =
    a.word