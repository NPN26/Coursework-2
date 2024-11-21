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

let rec genValidMoves (p:pos) (ps:pos list) lst=
  match lst with
  | [] -> []
  | h::t -> if isValidMove p ps h then h::genValidMoves p ps t else genValidMoves p ps t;;

let rec genMovesList (p:pos) (ps:pos list) lst=
  match lst with
  | [] -> []
  | h::t -> 
    let possibleMove = genValidMoves p ps h in 
    if possibleMove = [] then genMovesList p ps t else possibleMove::genMovesList p ps t;;

(* b (6 marks) *)
(* allMoves : pos -> pos list -> move list list *)
let allMoves p ps =
(* Logic:
  1. Generate a list of valid moves from a position
  2. Generate a list of validSeq for all possible moves
  3. Filter out invalid moves
Generates a list of valisSeq for all possible moves from a position
*)