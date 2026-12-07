module type Empty = sig end

let%expect_test "library links" =
  let modules =
    [
      (module Minml.Error : Empty);
      (module Minml.Eval : Empty);
      (module Minml.Exhaustive : Empty);
      (module Minml.Infer : Empty);
      (module Minml.Lexer : Empty);
      (module Minml.Parse : Empty);
      (module Minml.Pretty : Empty);
      (module Minml.Syntax : Empty);
      (module Minml.Types : Empty);
      (module Minml.Unify : Empty);
    ]
  in
  Printf.printf "%d\n" (List.length modules);
  [%expect {| 10 |}]
