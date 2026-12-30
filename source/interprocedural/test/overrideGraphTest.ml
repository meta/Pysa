(*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 *)

open Core
open OUnit2
open Ast
open Interprocedural
open Test

let setup ?(other_sources = []) ~context ~handle source =
  let project =
    let external_sources = List.map other_sources ~f:(fun { handle; source } -> handle, source) in
    InterproceduralTest.ScratchPyrePysaProject.setup
      ~external_sources
      ~context
      ~requires_type_of_expressions:false
      [handle, source]
  in
  InterproceduralTest.ScratchPyrePysaProject.read_only_api project


let test_method_overrides context =
  let assert_method_overrides ?(other_sources = []) source ~expected =
    let qualifier_name = "test" in
    let handle = Format.asprintf "%s.py" qualifier_name in
    let qualifier = Ast.Reference.create qualifier_name in
    let pyrefly_api = setup ~other_sources ~context ~handle source in
    let expected =
      let create_callables (member, overriding_types) =
        let method_name = Reference.last !&member in
        ( InterproceduralTest.resolve_method_target_from_reference_exn ~pyrefly_api !&member,
          overriding_types
          |> List.map ~f:(fun overriding_class ->
                 match
                   Reference.create ~prefix:!&overriding_class method_name
                   |> InterproceduralTest.resolve_method_target_from_reference_exn ~pyrefly_api
                   |> Target.as_regular_exn
                 with
                 | Target.Regular.Method callable_id -> callable_id
                 | _ -> failwith "expected a method target")
          |> List.dedup_and_sort ~compare:PyreflyTypes.CallableId.compare )
      in
      List.map expected ~f:create_callables
    in
    let overrides_map =
      OverrideGraph.Heap.from_qualifier
        ~pyrefly_api
        ~skip_overrides_targets:Ast.Reference.SerializableSet.empty
        qualifier
    in
    let expected_overrides = OverrideGraph.Heap.of_alist_exn expected in
    assert_equal
      ~cmp:OverrideGraph.Heap.equal
      ~printer:OverrideGraph.Heap.show
      expected_overrides
      overrides_map
  in
  assert_method_overrides
    {|
      class Foo:
        def foo(): pass
      class Bar(Foo):
        def foo(): pass
      class Baz(Bar):
        def foo(): pass
        def baz(): pass
      class Qux(Foo):
        def foo(): pass
    |}
    ~expected:["test.Bar.foo", ["test.Baz"]; "test.Foo.foo", ["test.Bar"; "test.Qux"]];

  (* We don't register any overrides at all for classes in test files. *)
  assert_method_overrides
    {|
      from unittest.case import TestCase
      class Foo:
        def foo(): pass
      class Bar(Foo):
        def foo(): pass
      class Test(TestCase):
        class Baz(Foo):
          def foo(): pass
    |}
    ~expected:[];
  assert_method_overrides
    ~other_sources:
      [
        {
          handle = "module.py";
          source =
            {|
        import module
        class Baz(module.Foo):
          def foo(): pass
      |};
        };
      ]
    {|
      import module
      class Test(unittest.case.TestCase):
        class Bar(module.Foo):
          def foo(): pass
    |}
    ~expected:[]


let test_expand_override_targets _ =
  let callable_id index =
    PyreflyTypes.CallableId.encode
      ~module_id:(PyreflyTypes.ModuleId.from_int 0)
      (PyreflyTypes.LocalFunctionId.create_function (PyreflyTypes.FuncDefIndex.from_int index))
  in
  let a, b, c, d = callable_id 1, callable_id 2, callable_id 3, callable_id 4 in
  let method_target = Target.create_method in
  let override_target = Target.create_override in
  let assert_expansion ~edges ~callees ~expected =
    let graph =
      edges
      |> List.map ~f:(fun (member, overrides) -> method_target member, overrides)
      |> OverrideGraph.Heap.of_alist_exn
      |> OverrideGraph.SharedMemory.from_heap
    in
    Exn.protect
      ~finally:(fun () -> OverrideGraph.SharedMemory.cleanup graph)
      ~f:(fun () ->
        let handle = OverrideGraph.SharedMemory.read_only graph in
        let actual = OverrideGraph.SharedMemory.ReadOnly.expand_override_targets handle callees in
        assert_equal
          ~cmp:(List.equal Target.equal)
          ~printer:(List.to_string ~f:(Format.asprintf "%a" Target.pp))
          (List.dedup_and_sort ~compare:Target.compare expected)
          actual)
  in
  (* A self edge must not prevent reaching other overrides. *)
  assert_expansion
    ~edges:[a, [a; b]]
    ~callees:[override_target a]
    ~expected:[method_target a; method_target b];
  (* Cycles longer than one edge, including an outgoing edge, must also terminate. *)
  assert_expansion
    ~edges:[a, [b]; b, [a; c]]
    ~callees:[override_target a]
    ~expected:[method_target a; method_target b; method_target c];
  (* Preserve the reachable targets of an acyclic diamond, even if a method is also explicit. *)
  assert_expansion
    ~edges:[a, [b; c]; b, [d]; c, [d]]
    ~callees:[method_target a; override_target a; override_target b; Target.create_function d]
    ~expected:
      [
        method_target a;
        method_target b;
        method_target c;
        method_target d;
        Target.create_function d;
      ];
  assert_expansion
    ~edges:[a, [b]]
    ~callees:[method_target a]
    ~expected:[method_target a];
  assert_expansion ~edges:[] ~callees:[] ~expected:[]


let () =
  "overrideGraph"
  >::: [
         "overrides" >:: test_method_overrides;
         "expand_override_targets" >:: test_expand_override_targets;
       ]
  |> Test.run
