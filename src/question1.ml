(** CW2, QUESTION 1 **)

type pos = int * int
type move = NE | NW | SE | SW

(*---------------------------------------------------------------------------------------*)
(* Helper Functions *)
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

(*---------------------------------------------------------------------------------------*)
(* a (4 marks) *)

(* isValidSeq : pos -> pos list -> move list -> bool *)
let rec isValidSeq (cpos: pos) (lpos : pos list) (m: move list) : bool =
  match m with
  | [] -> true
  | h::t -> 
    let npos = nextPos cpos h in
      if eitherAll npos lpos then 
        let nlpos = delete npos lpos in
          let nnpos = nextPos npos h in
            isValidSeq nnpos nlpos t
      else false;;

(*---------------------------------------------------------------------------------------*)
(* Helper Functions *)
let rec append lst1 lst2 = 
  match lst1 with
    | [] -> lst2
    | h::t -> h::(append t lst2);;

let rec insert pos lst = 
  match lst with
    | [] -> [pos]
    | a::l -> a::(insert pos l);;

let rec addMoves (cpos: pos) (lpos : pos list) (cm : move list) (tm: move list list) : move list list =
  if isValidSeq cpos lpos (append cm [NE]) && isValidSeq cpos lpos (append cm [SE]) && isValidSeq cpos lpos (append cm [NW]) && isValidSeq cpos lpos (append cm [SW]) then
    tm
  else
  let tm = if isValidSeq cpos lpos (append cm [NE]) then
              let ncm = append cm [NE] in
                addMoves cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  let tm = if isValidSeq cpos lpos (append cm [NW]) then
              let ncm = append cm [NW] in
                addMoves cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  let tm = if isValidSeq cpos lpos (append cm [SE]) then
              let ncm = append cm [SE] in
                addMoves cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  let tm = if isValidSeq cpos lpos (append cm [SW]) then
              let ncm = append cm [SW] in
                addMoves cpos (insert cpos lpos) ncm (ncm::tm)
           else tm in
  tm;;

(*---------------------------------------------------------------------------------------*)
(* b (6 marks) *)

(* allMoves : pos -> pos list -> move list list *)
let allMoves p ps = addMoves p ps [] [];;
