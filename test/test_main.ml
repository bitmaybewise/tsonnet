(* Single entry point for the test suite.

   Each module exposes a [tests] value instead of calling [Alcotest.run]
   itself. That keeps all suites in one process, so test modules can share
   helpers (e.g. [Test_ast_gen.arbitrary_expr]) without a module initializer
   calling [Alcotest.run] and exiting before the other suites run. *)

let () =
  Alcotest.run "Tsonnet"
    (List.concat [
       Test_ast_gen.tests;
       Test_env.tests;
       Test_interpreter.tests;
       Test_type.tests;
     ])
