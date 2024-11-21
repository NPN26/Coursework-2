(** CW2, QUESTION 1 **)

type pos = int * int
type move = NE | NW | SE | SW

(*---------------------------------------------------------------------------------------*)
(* Helper Functions *)
let rec append lst1 lst2 = 
  match lst1 with
    | [] -> lst2
    | h::t -> h::(append t lst2);;

let rec eitherAll pos lst = 
  match lst with
    | [] -> false
    | a::l -> a = pos || eitherAll pos l;;

let rec delete pos lst = 
  match lst with
    | [] -> []
    | a::l -> if a = pos then l else a::(delete pos l);;

let nextPos (cpos: pos) (m: move) : pos =
  match m with
  | NE -> let (x,y) = cpos in (x+1,y+1)
  | NW -> let (x,y) = cpos in (x-1,y+1)
  | SE -> let (x,y) = cpos in (x+1,y-1)
  | SW -> let (x,y) = cpos in (x-1,y-1);;

let rec reverse l1 l2 =
  match l1 with
    [] -> l2
  | a :: l -> reverse l (a :: l2);;

let rec mem x lst =
  match lst with
  | [] -> false
  | a::l -> a=x || mem x l;;

let rec insert pos lst = 
  match lst with
    | [] -> [pos]
    | a::l -> a::(insert pos l);;

(* function that checks if one list has the same prefix elements in order with another list *)
let rec hasSamePrefix lst1 lst2 =
  match lst1, lst2 with
  | _, [] -> true
  | [], _ -> false
  | h1::t1, h2::t2 -> h1 = h2 && hasSamePrefix t1 t2

let rec customFilter (move: move list) (lst: move list list) (filterdlst : move list list) (isfiltered:bool): (move list list*bool) =
  match lst with
  | [] -> (filterdlst,isfiltered)
  | hd::tl -> 
    if move = hd then let newLst = insert hd filterdlst in customFilter move tl newLst isfiltered else
    if hasSamePrefix move hd then customFilter move tl filterdlst true else let newLst = insert hd filterdlst in customFilter move tl newLst isfiltered;;

let rec checkPrefixes (slst: move list list) (flst: move list list) : move list list =
  match slst with
  | [] -> flst
  | hd::tl -> 
    let (lst,isfil) = customFilter hd slst [] false in 
      if isfil then checkPrefixes lst lst else checkPrefixes tl (append [hd] flst);;

let rec contains move lst =
  match lst with
  | [] -> false
  | hd::tl -> if move = hd then true else contains move tl;;

let rec filter f lst =
  match lst with
  | [] -> []
  | hd :: tl ->
      if f hd then
        hd :: filter f tl
      else
        filter f tl;;

let rec isSeqOkay (cpos: pos) (lpos : pos list) (m: move list) : bool =
  match m with
  | [] -> true
  | h::t -> 
    let npos = nextPos cpos h in
      if eitherAll npos lpos then 
        let nlpos = delete npos lpos in
          let nnpos = nextPos npos h in
            if eitherAll nnpos lpos then false else isSeqOkay nnpos nlpos t
      else false;;

let rec genSeq (cpos: pos) (lpos : pos list) (cm : move list) (tm: move list list) : move list list =
  if isSeqOkay cpos lpos (append cm [NE]) && isSeqOkay cpos lpos (append cm [SE]) && isSeqOkay cpos lpos (append cm [NW]) && isSeqOkay cpos lpos (append cm [SW]) then
    tm
  else
  let tm = if isSeqOkay cpos lpos (append cm [NE]) then
              let ncm = append cm [NE] in
                genSeq cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  let tm = if isSeqOkay cpos lpos (append cm [NW]) then
              let ncm = append cm [NW] in
                genSeq cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  let tm = if isSeqOkay cpos lpos (append cm [SE]) then
              let ncm = append cm [SE] in
                genSeq cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  let tm = if isSeqOkay cpos lpos (append cm [SW]) then
              let ncm = append cm [SW] in
                genSeq cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  tm;;


(*---------------------------------------------------------------------------------------*)
(* a (4 marks) *)

(* isValidSeq : pos -> pos list -> move list -> bool *)
let isValidSeq (cpos: pos) (lpos : pos list) (m: move list) : bool =
  let seqList = genSeq cpos lpos [] [] in
    if seqList = [] then true else
      let filteredList = checkPrefixes seqList [] in
        contains m filteredList;;

(*---------------------------------------------------------------------------------------*)
(* b (6 marks) *)

(* allMoves : pos -> pos list -> move list list *)
let allMoves p ps = filter (isValidSeq p ps) (genSeq p ps [] []);;
