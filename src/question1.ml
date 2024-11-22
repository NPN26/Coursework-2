(** CW2, QUESTION 1 **)

type pos = int * int;;
type move = NE | NW | SE | SW;;

(* Helper Functions *)
let movePos (x,y) = function
  | NE -> (x+1,y+1)
  | NW -> (x-1,y+1)
  | SE -> (x+1,y-1)
  | SW -> (x-1,y-1);;

let rec remove ele lst =
  match lst with
  | [] -> []
  | h::t -> if h = ele then t else h::remove ele t;;

let rec contains ele lst =
  match lst with
  | [] -> false
  | h::t -> if h = ele then true else contains ele t;;

(* Helper function to check if a move is valid from a position *)
let isValidMove pos ps move =
  let nextpos = movePos pos move in
  let landpos = movePos nextpos move in
  contains nextpos ps && not (contains landpos ps)

let rec checkAdjacent pos ps lst=
  match lst with
  | [] -> false
  | h::t -> if isValidMove pos ps h then true else checkAdjacent pos ps t;;

(* a (4 marks) *)
(* isValidSeq : pos -> pos list -> move list -> bool *)
let rec isValidSeq (p:pos) (ps: pos list) (ms: move list):bool =
  match ms with
  | [] -> not (checkAdjacent p ps [NE;NW;SE;SW])  (* No more moves, should not have adjacent pieces *)
  | h::t -> 
      if isValidMove p ps h then
        (* Valid capture move, continue with remaining moves *)
        let capturep = movePos p h in
        let landp = movePos capturep h in
        isValidSeq landp (remove capturep ps) t
      else false
(* Logic:
  1. check if move is valid and remove opponent if captured
    a. opponent piece should be adjacent
    b. opponent piece should be in the direction of the move
    c. land position should be empty
  2. after ms is empty, check for opponents piece in adjcent squares and return false if found
*)

let rec append lst1 lst2 = 
  match lst1 with
  | [] -> lst2
  | h::t -> h::(append t lst2)

let rec filterMap f lst =
  match lst with
  | [] -> []
  | h::t ->
      match f h with
      | Some x -> x::(filterMap f t)
      | None -> filterMap f t

let rec fold f acc lst =
  match lst with
  | [] -> acc
  | h::t -> fold f (f acc h) t

let rec length lst =
  match lst with
  | [] -> 0
  | _::t -> 1 + length t

let rec filter f lst =
  match lst with
  | [] -> []
  | h::t -> if f h then h::(filter f t) else filter f t

let tryMove pos ps move =
  if isValidMove pos ps move then
    let nextPos = movePos pos move in
    let landPos = movePos nextPos move in
    Some (move, landPos, remove nextPos ps)
  else None

let findMoves pos ps =
  let moves = [NE; NW; SE; SW] in
  filterMap (fun m -> tryMove pos ps m) moves

let rec extendSequence pos ps seq =
  let possibleMoves = findMoves pos ps in
  match possibleMoves with
  | [] -> if seq = [] then [] else [seq]
  | moves ->
      fold (fun acc (move, newPos, newPs) ->
        let newSeq = append seq [move] in
        append acc (extendSequence newPos newPs newSeq)
      ) [] moves

(* b (6 marks) *)

(* allMoves : pos -> pos list -> move list list *)
let allMoves (p:pos) (ps:pos list) : move list list =
  let sequences = extendSequence p ps [] in
  match sequences with
  | [] -> []
  | seqs ->
      let maxLen = fold (fun acc seq -> max acc (length seq)) 0 seqs in
      filter (fun seq -> length seq = maxLen) seqs