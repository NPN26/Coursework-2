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
let rec varsOf (exp:bexp) : string list =
  let unfilteredList =
    match exp with
    | True -> []
    | False -> []
    | Var v -> [v]
    | Neg v -> varsOf v
    | And (v1,v2) -> append (varsOf v1) (varsOf v2)
    | Or (v1,v2) -> append (varsOf v1) (varsOf v2) in
  removeDuplicates unfilteredList;;

(* d (4 marks) *)

let rec map f lst =
  match lst with
  | [] -> []
  | h :: t -> (f h) :: (map f t);;

let rec allEnvs (vars:string list) : env list =
  match vars with
  | [] -> [[]]
  | v :: l -> let rest = allEnvs l in
              append (map (fun x -> (v, true) :: x) rest)  (map (fun x -> (v, false) :: x) rest);;

(* allEnvs : string list -> env list *)
let rec allEnvs (vars:string list) : env list =
  match vars with
  | [] -> [[]]
  | v :: l -> 
    let rest = allEnvs l in
    append (map (fun x -> (v, true) :: x) rest)  (map (fun x -> (v, false) :: x) rest);;

(* e (2 marks) *)

(* isAlwaysTrue : bexp -> bool *)
let rec isAlwaysTrue (exp:bexp) : bool =
  let vars = varsOf exp in
  let envs = allEnvs vars in
  let rec check envs =
    match envs with
    | [] -> true
    | h :: t -> if eval exp h then check t else false in
  check envs;;

(* f (5 marks) *)

let rec assocCheck x env =
  match env with
  | [] -> false
  | (a, _) :: l -> if a = x then true else assocCheck x l;;


(* simplify : bexp -> env -> bexp *)
let rec simplify (exp:bexp) (env:env) : bexp =
  match exp with
  | True -> True
  | False -> False
  | Var v -> if assocCheck v env then if assoc v env then True else False else Var v
  | Neg v -> 
      let simplified_v = simplify v env in
      (match simplified_v with
       | True -> False
       | False -> True
       | _ -> Neg simplified_v)
  | And (v1, v2) -> 
      let simplified_v1 = simplify v1 env in
      let simplified_v2 = simplify v2 env in
      (match (simplified_v1, simplified_v2) with
       | (True, e) | (e, True) -> e
       | (False, _) | (_, False) -> False
       | _ -> And (simplified_v1, simplified_v2))
  | Or (v1, v2) -> 
      let simplified_v1 = simplify v1 env in
      let simplified_v2 = simplify v2 env in
      (match (simplified_v1, simplified_v2) with
       | (False, e) | (e, False) -> e
       | (True, _) | (_, True) -> True
       | _ -> Or (simplified_v1, simplified_v2));;
