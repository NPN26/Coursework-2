(** CW2, QUESTION 1 
    Implementation of a Checkers/Draughts Move Validator and Generator **)

(** Basic type definitions for board positions and moves *)
type pos = int * int;;
type move = NE | NW | SE | SW;;

(** 
 * Calculates the new position after making a move
 * @param pos - Starting position (x,y)
 * @param move - Direction to move (NE|NW|SE|SW)
 * @return New position after move
 *)
let movePos (x,y) = function
  | NE -> (x+1,y+1)
  | NW -> (x-1,y+1)
  | SE -> (x+1,y-1)
  | SW -> (x-1,y-1);;

(**
 * Removes first occurrence of an element from a list
 * @param ele - Element to remove
 * @param lst - Input list
 * @return New list with first occurrence of ele removed
 *)
let rec remove ele lst =
  match lst with
  | [] -> []
  | h::t -> if h = ele then t else h::remove ele t;;

(**
 * Checks if an element exists in a list
 * @param ele - Element to search for
 * @param lst - List to search in
 * @return true if element is found
 *)
let rec contains ele lst =
  match lst with
  | [] -> false
  | h::t -> if h = ele then true else contains ele t;;

(**
 * Validates if a move is legal from current position
 * @param pos - Current position
 * @param ps - List of piece positions
 * @param move - Proposed move direction
 * @return true if move captures an opponent's piece legally
 *)
let isValidMove pos ps move =
  let nextpos = movePos pos move in
  let landpos = movePos nextpos move in
  contains nextpos ps && not (contains landpos ps);;

(**
 * Checks if any valid moves exist in given directions
 * @param pos - Current position
 * @param ps - List of piece positions
 * @param lst - List of moves to check
 * @return true if any move in lst is valid
 *)
let rec checkAdjacent pos ps lst=
  match lst with
  | [] -> false
  | h::t -> if isValidMove pos ps h then true else checkAdjacent pos ps t;;

(**
 * Part A: Validates a sequence of moves
 * @param p - Starting position
 * @param ps - List of piece positions
 * @param ms - Sequence of moves to validate
 * @return true if entire sequence is valid
 *)
let rec isValidSeq (p:pos) (ps: pos list) (ms: move list):bool =
  match ms with
  | [] -> not (checkAdjacent p ps [NE;NW;SE;SW])  (* No more moves, should not have adjacent pieces *)
  | h::t -> 
      if isValidMove p ps h then
        (* Valid capture move, continue with remaining moves *)
        let capturep = movePos p h in
        let landp = movePos capturep h in
        isValidSeq landp (remove capturep ps) t
      else false;;
(* Logic:
  1. check if move is valid and remove opponent if captured
    a. opponent piece should be adjacent
    b. opponent piece should be in the direction of the move
    c. land position should be empty
  2. after ms is empty, check for opponents piece in adjcent squares and return false if found
*)

(**
 * Concatenates two lists
 * @param lst1 - First list
 * @param lst2 - Second list
 * @return Combined list
 *)
let rec append lst1 lst2 = 
  match lst1 with
  | [] -> lst2
  | h::t -> h::(append t lst2);;

(**
 * Maps and filters a list simultaneously
 * @param f - Function returning Some value to keep or None to filter
 * @param lst - Input list
 * @return Filtered and mapped list
 *)
let rec filterMap f lst =
  match lst with
  | [] -> []
  | h::t ->
      match f h with
      | Some x -> x::(filterMap f t)
      | None -> filterMap f t;;

(**
 * Folds a list using an accumulator
 * @param f - Function to apply
 * @param acc - Accumulator
 * @param lst - Input list
 * @return Final accumulated value
 *)
let rec fold f acc lst =
  match lst with
  | [] -> acc
  | h::t -> fold f (f acc h) t;;

(**
 * Calculates length of a list
 * @param lst - Input list
 * @return Number of elements in list
 *)
let rec length lst =
  match lst with
  | [] -> 0
  | _::t -> 1 + length t;;

(**
 * Filters list based on predicate
 * @param f - Predicate function
 * @param lst - Input list
 * @return Filtered list
 *)
let rec filter f lst =
  match lst with
  | [] -> []
  | h::t -> if f h then h::(filter f t) else filter f t;;

(**
 * Attempts to make a move from current position
 * @param pos - Current position
 * @param ps - Piece positions
 * @param move - Proposed move
 * @return Some(move, new position, updated pieces) if valid, None if invalid
 *)
let tryMove pos ps move =
  if isValidMove pos ps move then
    let nextPos = movePos pos move in
    let landPos = movePos nextPos move in
    Some (move, landPos, remove nextPos ps)
  else None;;

(**
 * Finds all possible moves from current position
 * @param pos - Current position
 * @param ps - Piece positions
 * @return List of (move, new position, remaining pieces) tuples
 *)
let findMoves pos ps =
  let moves = [NE; NW; SE; SW] in
  filterMap (fun m -> tryMove pos ps m) moves;;

(**
 * Recursively builds all possible move sequences
 * @param pos - Current position
 * @param ps - Piece positions
 * @param seq - Current sequence being built
 * @return List of all possible move sequences
 *)
let rec extendSequence pos ps seq =
  let possibleMoves = findMoves pos ps in
  match possibleMoves with
  | [] -> if seq = [] then [] else [seq]
  | moves ->
      fold (fun acc (move, newPos, newPs) ->
        let newSeq = append seq [move] in
        append acc (extendSequence newPos newPs newSeq)
      ) [] moves;;

(**
 * Part B: Generates all possible maximum-length move sequences
 * @param p - Starting position
 * @param ps - Piece positions
 * @return List of all possible maximum-length move sequences
 *)
let allMoves (p:pos) (ps:pos list) : move list list =
  let sequences = extendSequence p ps [] in
  match sequences with
  | [] -> []
  | seqs ->
      let maxLen = fold (fun acc seq -> max acc (length seq)) 0 seqs in
      filter (fun seq -> length seq = maxLen) seqs;;
(* Logic:
  1. find all possible moves from current position
  2. for each move, extend the sequence and find all possible moves from new position
  3. if no more moves are possible, return the sequence
  4. if sequence is empty, return empty list
  5. filter sequences with maximum length
*)

isValidSeq (1,1) [] [];;
not (isValidSeq (1,1) [(2,2)] []);;
isValidSeq (1,1) [(2,2)] [NE];;
isValidSeq (1,1) [(2,2);(4,4)] [NE;NE];;
not (isValidSeq (1,1) [] [NE]);;
not (isValidSeq (1,1) [(2,2);(3,3)] [NE]);;

allMoves (1,1) [] = [];;
allMoves (1,1) [(2,2)] = [[NE]];;
allMoves (1,1) [(2,2);(4,4)] = [[NE;NE]];;
allMoves (1,1) [(2,2);(4,4);(6,6)] = [[NE;NE;NE]];;
allMoves (2,2) [(3,3);(1,3)] = [[NE];[NW]] || allMoves (2,2) [(3,3);(1,3)] = [[NW];[NE]];;