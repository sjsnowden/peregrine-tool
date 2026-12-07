open Peregrine
open Datatypes

let rec nat = function
  | 0 -> O
  | n -> S (nat (n - 1))

let () =
  let input = List.map nat [3; 1; 3; 2; 1] in
  let expected = List.map nat [3; 2; 1] in
  assert (EHindleyMilner.dedup_nat input = expected);
  assert (EHindleyMilner.dedup_nat [] = []);
  (* This invokes the extracted implementation through a real inference
     caller. Recomputing each tail makes 40 free variables impractical. *)
  let variables = List.init 40 nat in
  let ty =
    List.fold_right
      (fun variable body -> ExAst.TArr (ExAst.TVar variable, body))
      variables ExAst.TBox
  in
  let quantified, body = EHindleyMilner.generalize [] ty in
  assert (quantified = variables);
  assert (body = ty)
