(** CW2, QUESTION 2 **)

(* a (2 marks) *)

type bexp =
| True
| False
| Var of string
| Neg of bexp
| And of bexp * bexp
| Or of bexp * bexp;;

(* b (3 marks) *)

type env = (string * bool) list

exception UndefinedVariable of string;;

let rec assoc x env =
  match env with
  | [] -> raise (UndefinedVariable x)
  | (a, b) :: l -> if a = x then b else assoc x l;;

(* eval : bexp -> env -> bool *)
let rec eval exp env = 
  match exp with
  | True -> true
  | False -> false
  | Var v -> assoc v env
  | Neg v -> not (eval v env)
  | And (v1,v2) -> (eval v1 env) && (eval v2 env)
  | Or (v1,v2) -> (eval v1 env) || (eval v2 env);;

(* c (4 marks) *)

let rec append lst1 lst2 = 
  match lst1 with
    | [] -> lst2
    | h::t -> h::(append t lst2);;

let rec filter f lst =
  match lst with
  | [] -> []
  | h :: t -> if f h then h :: (filter f t) else filter f t;;

let rec removeDuplicates lst =
  match lst with
  | [] -> []
  | h :: t -> h :: (removeDuplicates (filter (fun x -> x <> h) t));;

(* varsOf : bexp -> string list *)
let varsOf = failwith "Not implemented"

(* d (4 marks) *)

(* allEnvs : string list -> env list *)
let allEnvs = failwith "Not implemented"

(* e (2 marks) *)

(* isAlwaysTrue : bexp -> bool *)
let isAlwaysTrue = failwith "Not implemented"

(* f (5 marks) *)

(* simplify : bexp -> env -> bexp *)
let simplify = failwith "Not implemented"
