(** CW2, QUESTION 2 **)

(** 
 * Part A
 * Defines the abstract syntax tree for boolean expressions
 * Examples:
 * - True, False: boolean constants
 * - Var "x": variable reference
 * - Neg (Var "x"): logical NOT of x
 * - And (Var "x", Var "y"): logical AND of x and y
 * - Or (Var "x", Var "y"): logical OR of x and y
 *)
 type bexp =
 | True
 | False
 | Var of string
 | Neg of bexp
 | And of bexp * bexp
 | Or of bexp * bexp;;
 
 (**
  * Part B
  * Environment is represented as an association list of variable names to boolean values
  * Design choice: Using association list for simplicity and direct pattern matching
  *)
 type env = (string * bool) list
 
 (** Raised when a variable is not found in the environment *)
 exception UndefinedVariable of string;;
 
 (** 
  * Looks up a variable's value in the environment
  * @param x - The variable name to search for
  * @param env - The environment list to search in
  * @return The boolean value associated with the variable
  * @raises UndefinedVariable if the variable is not found
  *)
 let rec assoc x env =
   match env with
   | [] -> raise (UndefinedVariable x)
   | (a, b) :: l -> if a = x then b else assoc x l;;
 
 (** 
  * Evaluates a boolean expression using the provided environment
  * @param exp - The boolean expression to evaluate
  * @param env - The environment containing variable values
  * @return The resulting boolean value after evaluation
  *)
 let rec eval exp env = 
   match exp with
   | True -> true
   | False -> false
   | Var v -> assoc v env
   | Neg v -> not (eval v env)
   | And (v1,v2) -> (eval v1 env) && (eval v2 env)
   | Or (v1,v2) -> (eval v1 env) || (eval v2 env);;
 
 (**
  * Part C
  * Helper functions for list manipulation and duplicate removal
  *)
 
 (** 
  * Concatenates two lists
  * @param lst1 - First list
  * @param lst2 - Second list
  * @return A new list containing all elements from lst1 followed by lst2
  *)
 let rec append lst1 lst2 = 
   match lst1 with
     | [] -> lst2
     | h::t -> h::(append t lst2);;
 
 (**
  * Filters a list based on a predicate function
  * @param f - The predicate function returning bool
  * @param lst - The input list to filter
  * @return A new list containing only elements for which f returns true
  *)
 let rec filter f lst =
   match lst with
   | [] -> []
   | h :: t -> if f h then h :: (filter f t) else filter f t;;
 
 (**
  * Removes duplicate elements from a list
  * @param lst - The input list
  * @return A new list with duplicates removed, preserving first occurrence
  *)
 let rec removeDuplicates lst =
   match lst with
   | [] -> []
   | h :: t -> h :: (removeDuplicates (filter (fun x -> x <> h) t));;
 
 (** 
  * Extracts all unique variables from a boolean expression
  * @param exp - The boolean expression to analyze
  * @return A list of unique variable names used in the expression
  *)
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
 
 (**
  * Part D
  * Generates all possible variable assignments for a list of variables
  * Design choice: Uses recursive approach to build combinations
  * Example: allEnvs ["x"] generates [("x", true)]; [("x", false)]
  *)
 
 (**
  * Applies a function to all elements of a list
  * @param f - The function to apply to each element
  * @param lst - The input list
  * @return A new list with f applied to each element
  *)
 let rec map f lst =
   match lst with
   | [] -> []
   | h :: t -> (f h) :: (map f t);;
 
 (**
  * Generates all possible boolean assignments for a list of variables
  * @param vars - List of variable names
  * @return List of all possible environments (variable assignments)
  * Example: allEnvs ["x"] -> [[("x", true)]; [("x", false)]]
  *)
 let rec allEnvs (vars:string list) : env list =
   match vars with
   | [] -> [[]]
   | v :: l -> let rest = allEnvs l in
               append (map (fun x -> (v, true) :: x) rest)  (map (fun x -> (v, false) :: x) rest);;
 
 (** 
  * Part E
  * Checks if a boolean expression is true for all possible variable assignments
  * Implementation: Generates all possible environments and checks each one
  * @param exp - boolean expression to check
  * @return true if expression is a tautology, false otherwise
  *)
 let isAlwaysTrue (exp:bexp) : bool =
   let vars = varsOf exp in
   let envs = allEnvs vars in
   let rec check envs =
     match envs with
     | [] -> true
     | h :: t -> if eval exp h then check t else false in
   check envs;;
 
 (**
  * Part F
  *)
 
 (**
  * Checks if a variable exists in an environment
  * @param x - The variable name to check
  * @param env - The environment to search in
  * @return true if the variable exists in the environment
  *)
 let rec assocCheck x env =
   match env with
   | [] -> false
   | (a, _) :: l -> if a = x then true else assocCheck x l;;
 
 (**
  * Simplifies a boolean expression using partial variable assignments
  * @param exp - The boolean expression to simplify
  * @param env - Partial environment for simplification
  * @return A simplified boolean expression
  * 
  * Simplification rules:
  * - Variables in env are replaced with their values
  * - true && e = e
  * - false && e = false
  * - true || e = true
  * - false || e = e
  * - not true = false
  * - not false = true
  *)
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
        | (e1, Neg e2) when e1 = e2 -> False  (* e && not e = false *)
        | (False, _) -> False  (* false && e = false *)
        | (_, False) -> False  (* e && false = false *)
        | (True, e) -> e      (* true && e = e *)
        | (e, True) -> e      (* e && true = e *)
        | _ -> And (simplified_v1, simplified_v2))
   | Or (v1, v2) -> 
       let simplified_v1 = simplify v1 env in
       let simplified_v2 = simplify v2 env in
       (match (simplified_v1, simplified_v2) with
         | (e1, Neg e2) when e1 = e2 -> True   (* e || not e = true *)
        | (True, _) -> True   (* true || e = true *)
        | (_, True) -> True   (* e || true = true *)
        | (False, e) -> e     (* false || e = e *)
        | (e, False) -> e     (* e || false = e *)
        | _ -> Or (simplified_v1, simplified_v2));;
 
 (** Test Cases demonstrating functionality of each part **)
 
 (* Test Cases, it should all output True *)
 
 (* a (2 marks) *)
 let test_bexp = And (Var "x", Neg (Or (Var "y", Var "x")));;
 
 (* b (3 marks) *)
 let env1 = [("x", true); ("y", false)];;
 let env2 = [("x", false); ("y", true)];;
 eval test_bexp env1 = false;;
 eval test_bexp env2 = false;;
 
 (* c (4 marks) *)
 varsOf test_bexp = ["x"; "y"] || varsOf test_bexp = ["y"; "x"];;
 
 (* d (4 marks) *)
 let all_envs = allEnvs ["x"; "y"];;
 List.length all_envs = 4;;
 List.mem [("x", true); ("y", true)] all_envs;;
 List.mem [("x", false); ("y", true)] all_envs;;
 List.mem [("x", true); ("y", false)] all_envs;;
 List.mem [("x", false); ("y", false)] all_envs;;
 
 (* e (2 marks) *)
 let exp1 = Or (Var "x", Neg (Var "x"));;
 let exp2 = Or (Var "x", Var "y");;
 isAlwaysTrue exp1 = true;;
 isAlwaysTrue exp2 = false;;
 
 (* f (5 marks) *)
 let env3 = [("x", true)];;
 let env4 = [("y", false)];;
 simplify test_bexp env3 = False;;
 simplify test_bexp env4 = False;;