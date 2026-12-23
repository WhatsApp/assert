%% Copyright (c) Meta Platforms, Inc. and affiliates.
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%% % @format
-module(wa_assert_SUITE).
%% erlfmt:ignore
% @fb-only: -oncall("whatsapp_server_devx").

%% Test server callbacks
-export([
    all/0
]).

%% Test cases
-export([
    assert_equal/1,
    assert_equal_sorted/1,
    assert_match/1,
    assert_not_match/1,
    assert_comparison/1,
    assert_map_comprehension/1,
    assert_multi_value_list_comprehension/1,
    assert_multi_value_map_comprehension/1,
    assert_nested_multi_value_comprehension/1,
    assert_call_with_bindings/1,
    assert_not_comparison_error_info/1,
    assert_greater_than/1,
    assert_less_than/1,
    assert_greater_than_or_equal/1,
    assert_less_than_or_equal/1,
    assert_in_range_inclusive/1,
    assert_in_range_exclusive/1,
    assert_equal_with_delta/1,
    assert_comparison_macros_preserve_error_info/1,
    maybe_format_comment/1,
    format_comment_integration/1,
    assert_intermediates_capture/1,
    assert_simple_comparison_no_intermediates/1,
    assert_excludes_local_bindings/1,
    assert_edge_cases_no_crash/1,
    assert_nested_calls_evaluated_once/1,
    assert_multiple_identical_calls/1,
    assert_counter_chaining_across_comparison/1,
    assert_deeply_nested_calls/1,
    assert_mixed_arithmetic_and_calls/1,
    assert_pure_function_repeated/1,
    assert_short_circuit_rhs_not_eagerly_evaluated/1,
    assert_short_circuit_nested/1,
    assert_short_circuit_nested_in_call/1,
    assert_short_circuit_rhs_intermediates/1,
    assert_short_circuit_rhs_skipped_no_intermediates/1,
    assert_short_circuit_rhs_crash_preserved/1,
    assert_short_circuit_nested_intermediates/1,
    assert_short_circuit_mixed_operators/1,
    format_where/1,
    format_error_output/1,
    format_repeated_calls_output/1,
    variable_collision_regression/1,
    format_intermediate_float_short_form/1,
    assert_match_expr_with_bindings/1
]).

-include_lib("assert/include/assert.hrl").

all() ->
    [
        assert_equal,
        assert_equal_sorted,
        assert_match,
        assert_not_match,
        assert_comparison,
        assert_map_comprehension,
        assert_multi_value_list_comprehension,
        assert_multi_value_map_comprehension,
        assert_nested_multi_value_comprehension,
        assert_call_with_bindings,
        assert_not_comparison_error_info,
        assert_greater_than,
        assert_less_than,
        assert_greater_than_or_equal,
        assert_less_than_or_equal,
        assert_in_range_inclusive,
        assert_in_range_exclusive,
        assert_equal_with_delta,
        assert_comparison_macros_preserve_error_info,
        maybe_format_comment,
        format_comment_integration,
        assert_intermediates_capture,
        assert_simple_comparison_no_intermediates,
        assert_excludes_local_bindings,
        assert_edge_cases_no_crash,
        assert_nested_calls_evaluated_once,
        assert_multiple_identical_calls,
        assert_counter_chaining_across_comparison,
        assert_deeply_nested_calls,
        assert_mixed_arithmetic_and_calls,
        assert_pure_function_repeated,
        assert_short_circuit_rhs_not_eagerly_evaluated,
        assert_short_circuit_nested,
        assert_short_circuit_nested_in_call,
        assert_short_circuit_rhs_intermediates,
        assert_short_circuit_rhs_skipped_no_intermediates,
        assert_short_circuit_rhs_crash_preserved,
        assert_short_circuit_nested_intermediates,
        assert_short_circuit_mixed_operators,
        format_where,
        format_error_output,
        format_repeated_calls_output,
        variable_collision_regression,
        format_intermediate_float_short_form,
        assert_match_expr_with_bindings
    ].

%%--------------------------------------------------------------------
%% TEST CASES

assert_equal(_Config) ->
    Expected = expected(),
    ?assertException(error, {assertEqual, _}, ?assertEqual(Expected, actual())).

assert_equal_sorted(_Config) ->
    Expected = expected_list(),
    ok = ?assertEqualSorted(Expected, actual_list()).

assert_match(_Config) ->
    Expected = expected(),
    ?assertException(error, {assertMatch, _}, ?assertMatch(Expected, actual())).

assert_not_match(_Config) ->
    ok = ?assertNotMatch({error, _}, {ok, 42}),
    Expected = expected(),
    ?assertException(error, {assertNotMatch, _}, ?assertNotMatch({ok, Expected}, {ok, 24})),
    ok = (fun() ->
        try
            ?assertNotMatch({ok, Expected}, {ok, 24}),
            error(expected_assertion_failure)
        catch
            error:{assertNotMatch, _}:Stacktrace ->
                [{_M, _F, _Args, Info} | _] = Stacktrace,
                ErrorInfo = proplists:get_value(error_info, Info),
                #{cause := Cause} = ErrorInfo,
                #{pins := Pins} = Cause,
                ?assertMatch(#{'Expected' := 24}, Pins),
                ok
        end
    end)(),
    ok = (fun() ->
        try
            ?assertNotMatch({ok, _}, {ok, 42}, "should not be ok"),
            error(expected_assertion_failure)
        catch
            error:{assertNotMatch, Props}:_ ->
                ?assertEqual("should not be ok", proplists:get_value(comment, Props)),
                ok
        end
    end)(),
    %% Complex patterns: map, nested tuple, multiple pins
    ok = ?assertNotMatch(#{status := error}, #{status => ok, data => 42}),
    ok = ?assertNotMatch({error, {timeout, _}}, {ok, done}),
    ok = (fun() ->
        Status = error,
        Code = 404,
        try
            ?assertNotMatch({Status, Code, _}, {error, 404, "not found"}),
            error(expected_assertion_failure)
        catch
            error:{assertNotMatch, _}:Stacktrace2 ->
                [{_, _, _, Info2} | _] = Stacktrace2,
                ErrorInfo2 = proplists:get_value(error_info, Info2),
                #{cause := Cause2} = ErrorInfo2,
                #{pins := Pins2} = Cause2,
                ?assertMatch(#{'Status' := error}, Pins2),
                ?assertMatch(#{'Code' := 404}, Pins2),
                ok
        end
    end)().

assert_comparison(_Config) ->
    Expected = expected(),
    Actual = 42,
    ?assertException(error, {assert, _}, ?assert(Expected > actual(Actual))).

assert_map_comprehension(_Config) ->
    Y = 12,
    ?assertException(
        error,
        {assert, _},
        ?assert(
            #{xy => {X, Y} || X <- []} < 42
        )
    ).

assert_multi_value_list_comprehension(_Config) ->
    Xs = [1, 2],
    Offset = 10,
    Expected = [1, 11, 2, 12],
    ?assertEqual(Expected, [X, X + Offset || X <:- Xs]),
    ?assertEqual([], [X, X + Offset || X <:- [], X > 0]),
    Cause =
        try
            ?assert([X, X + Offset || X <:- Xs] =:= []),
            error(expected_assertion_failure)
        catch
            error:{assert, _}:Stacktrace ->
                [{_, _, _, Info} | _] = Stacktrace,
                #{cause := ErrorCause} = proplists:get_value(error_info, Info),
                ErrorCause
        end,
    ?assertEqual(#{'Xs' => Xs, 'Offset' => Offset}, maps:get(pins, Cause)),
    ?assertEqual(Expected, maps:get(left, Cause)),
    ?assertEqual([], maps:get(intermediates, Cause, [])).

assert_multi_value_map_comprehension(_Config) ->
    Input = #{1 => 2, 3 => 4},
    Offset = 10,
    Expected = #{1 => 2, {tag, 1} => 12, 3 => 4, {tag, 3} => 14},
    ?assertEqual(Expected, #{K => V, {tag, K} => V + Offset || K := V <:- Input}),
    ?assertEqual(Input, #{K => V + Offset, K => V || K := V <:- Input}),
    Cause =
        try
            ?assert(#{K => V, {tag, K} => V + Offset || K := V <:- Input} =:= #{}),
            error(expected_assertion_failure)
        catch
            error:{assert, _}:Stacktrace ->
                [{_, _, _, Info} | _] = Stacktrace,
                #{cause := ErrorCause} = proplists:get_value(error_info, Info),
                ErrorCause
        end,
    ?assertEqual(#{'Input' => Input, 'Offset' => Offset}, maps:get(pins, Cause)),
    ?assertEqual(Expected, maps:get(left, Cause)),
    ?assertEqual([], maps:get(intermediates, Cause, [])).

assert_nested_multi_value_comprehension(_Config) ->
    ?assertEqual(
        [2, [22, 2]],
        [
            begin
                ?assert(X > 0),
                X
            end,
            begin
                Head = X + Offset,
                ?assertMatch(Head, Y),
                [Head, Z || Z <:- [X]]
            end
         || X <:- [1, 2] && Offset <:- [10, 20], Y <:- [X + Offset], X > 1
        ]
    ),
    ?assertEqual([1, 2], [X, X + 1 || {value, X} <- [skip, {value, 1}]]),
    X = 42,
    ?assert(X =:= 42).

assert_call_with_bindings(_Config) ->
    Expected = expected(),
    ?assertException(error, {assert, _}, ?assert(lists:member(Expected, [actual()]))).

assert_not_comparison_error_info(_Config) ->
    X = 10,
    Y = 5,
    try
        ?assertNot(X > Y),
        error(expected_assertion_failure)
    catch
        error:{assert, Props}:Stacktrace ->
            ?assertNot(proplists:get_value(expected, Props)),
            [{_M, _F, _Args, Info} | _] = Stacktrace,
            ErrorInfo = proplists:get_value(error_info, Info),
            #{cause := Cause, module := wa_assert, function := format_comparison_error} = ErrorInfo,
            #{left := 10, right := 5, operator := '>'} = Cause
    end,
    Items = [1, 2, 3],
    try
        ?assertNot(length(Items) =:= 3),
        error(expected_assertion_failure)
    catch
        error:{assert, Props2}:Stacktrace2 ->
            ?assertNot(proplists:get_value(expected, Props2)),
            Intermediates = get_intermediates(Stacktrace2),
            ?assert(has_intermediate("length(Items)", Intermediates)),
            ?assertEqual(3, get_intermediate("length(Items)", Intermediates))
    end,
    ?assertNot(false),
    ?assertNot(1 > 2),
    ?assertNot(lists:member(x, [a, b, c])).

%%--------------------------------------------------------------------
%% Comparison Assertion Tests
%%
%% Should be able to compare:
%% - Timestamps (large integers)
%% - Counts (small non-negative integers)
%% - Percentages and floats
%% - Negative numbers
%%--------------------------------------------------------------------

assert_greater_than(_Config) ->
    %% Basic integer comparisons
    ok = ?assertGreaterThan(10, 5),
    ok = ?assertGreaterThan(100, 0),
    %% Timestamp comparisons (large integers)
    Ts1 = 1737471235,
    Ts2 = 1737471234,
    ok = ?assertGreaterThan(Ts1, Ts2),
    %% Negative numbers
    ok = ?assertGreaterThan(-5, -10),
    %% Floats
    ok = ?assertGreaterThan(1.5, 1.0),
    ok = ?assertGreaterThan(0.001, 0.0),
    %% Failure cases
    ?assertException(error, {assert, _}, ?assertGreaterThan(5, 10)),
    ?assertException(error, {assert, _}, ?assertGreaterThan(10, 10)),
    %% With comment
    ok = ?assertGreaterThan(10, 5, "should be greater").

assert_less_than(_Config) ->
    %% Basic integer comparisons
    ok = ?assertLessThan(5, 10),
    ok = ?assertLessThan(0, 100),
    %% Queue sizes, error counts
    QueueSize = 50,
    MaxQueue = 100,
    ok = ?assertLessThan(QueueSize, MaxQueue),
    %% Negative numbers
    ok = ?assertLessThan(-10, -5),
    %% Floats
    ok = ?assertLessThan(1.0, 1.5),
    ok = ?assertLessThan(0.0, 0.001),
    %% Failure cases
    ?assertException(error, {assert, _}, ?assertLessThan(10, 5)),
    ?assertException(error, {assert, _}, ?assertLessThan(10, 10)),
    %% With comment
    ok = ?assertLessThan(5, 10, "should be less").

assert_greater_than_or_equal(_Config) ->
    %% Basic integer comparisons
    ok = ?assertGreaterThanOrEqual(10, 5),
    ok = ?assertGreaterThanOrEqual(10, 10),
    %% Zero checks (balance >= 0)
    Balance = 100,
    ok = ?assertGreaterThanOrEqual(Balance, 0),
    ok = ?assertGreaterThanOrEqual(0, 0),
    %% Negative numbers
    ok = ?assertGreaterThanOrEqual(-5, -10),
    ok = ?assertGreaterThanOrEqual(-5, -5),
    %% Floats
    ok = ?assertGreaterThanOrEqual(1.5, 1.5),
    ok = ?assertGreaterThanOrEqual(1.6, 1.5),
    %% Failure cases
    ?assertException(error, {assert, _}, ?assertGreaterThanOrEqual(5, 10)),
    ?assertException(error, {assert, _}, ?assertGreaterThanOrEqual(-1, 0)),
    %% With comment
    ok = ?assertGreaterThanOrEqual(10, 10, "should be at least threshold").

assert_less_than_or_equal(_Config) ->
    %% Basic integer comparisons
    ok = ?assertLessThanOrEqual(5, 10),
    ok = ?assertLessThanOrEqual(10, 10),
    %% Capacity checks (used =< max)
    Used = 80,
    Max = 100,
    ok = ?assertLessThanOrEqual(Used, Max),
    %% Negative numbers
    ok = ?assertLessThanOrEqual(-10, -5),
    ok = ?assertLessThanOrEqual(-5, -5),
    %% Floats
    ok = ?assertLessThanOrEqual(1.5, 1.5),
    ok = ?assertLessThanOrEqual(1.4, 1.5),
    %% Failure cases
    ?assertException(error, {assert, _}, ?assertLessThanOrEqual(10, 5)),
    ?assertException(error, {assert, _}, ?assertLessThanOrEqual(101, 100)),
    %% With comment
    ok = ?assertLessThanOrEqual(10, 10, "should not exceed threshold").

assert_in_range_inclusive(_Config) ->
    %% Percentage range (0-100)
    Percentage = 75,
    ok = ?assertInRangeInclusive(Percentage, 0, 100),
    ok = ?assertInRangeInclusive(0, 0, 100),
    ok = ?assertInRangeInclusive(100, 0, 100),
    %% HTTP status codes
    ok = ?assertInRangeInclusive(200, 200, 299),
    ok = ?assertInRangeInclusive(404, 400, 499),
    %% Negative ranges
    ok = ?assertInRangeInclusive(-5, -10, 0),
    ok = ?assertInRangeInclusive(-10, -10, -5),
    %% Floats
    ok = ?assertInRangeInclusive(1.5, 1.0, 2.0),
    ok = ?assertInRangeInclusive(0.5, 0.0, 1.0),
    %% Failure cases
    ?assertException(error, {assert, _}, ?assertInRangeInclusive(-1, 0, 100)),
    ?assertException(error, {assert, _}, ?assertInRangeInclusive(101, 0, 100)),
    ?assertException(error, {assert, _}, ?assertInRangeInclusive(199, 200, 299)),
    %% With comment
    ok = ?assertInRangeInclusive(50, 0, 100, "percentage must be valid").

assert_in_range_exclusive(_Config) ->
    ok = ?assertInRangeExclusive(2, 1, 3),
    ok = ?assertInRangeExclusive(50, 0, 100),
    %% Floats
    ok = ?assertInRangeExclusive(1.5, 1.0, 2.0),
    ok = ?assertInRangeExclusive(0.5, 0.0, 1.0),
    %% Computed bounds
    Size = 1000,
    Value = 250,
    ok = ?assertInRangeExclusive(Value, floor(Size * 0.15), ceil(Size * 0.35)),
    %% Failure cases
    ?assertException(error, {assert, _}, ?assertInRangeExclusive(1, 1, 3)),
    ?assertException(error, {assert, _}, ?assertInRangeExclusive(3, 1, 3)),
    ?assertException(error, {assert, _}, ?assertInRangeExclusive(0, 0, 100)),
    ?assertException(error, {assert, _}, ?assertInRangeExclusive(100, 0, 100)),
    %% With comment
    ok = ?assertInRangeExclusive(50, 0, 100, "value must be strictly between bounds").

assert_equal_with_delta(_Config) ->
    %% Float comparisons with tolerance
    ok = ?assertEqualWithDelta(3.14159, 3.14, 0.01),
    ok = ?assertEqualWithDelta(3.14159, 3.141, 0.001),
    %% Integer approximations
    ok = ?assertEqualWithDelta(100, 100.5, 1),
    ok = ?assertEqualWithDelta(100, 99, 1),
    %% Zero handling
    ok = ?assertEqualWithDelta(0.0, 0.0, 0.001),
    ok = ?assertEqualWithDelta(0.0, 0.0001, 0.001),
    %% Negative values
    ok = ?assertEqualWithDelta(-5.0, -5.1, 0.2),
    ok = ?assertEqualWithDelta(-100, -99, 2),
    %% Large values with delta
    ok = ?assertEqualWithDelta(1000000, 1000001, 10),
    %% Arithmetic expressions as arguments - parentheses in macro ensure
    %% correct evaluation, e.g. abs((10) - (15 - 3)) = abs(10 - 12) = 2, not abs(10 - 15 - 3) = 8
    ok = ?assertEqualWithDelta(10, 15 - 3, 3),
    ok = ?assertEqualWithDelta(20 + 5, 30 - 3, 5),
    %% Failure cases
    ?assertException(error, {assert, _}, ?assertEqualWithDelta(3.14159, 3.0, 0.01)),
    ?assertException(error, {assert, _}, ?assertEqualWithDelta(100, 102, 1)),
    ?assertException(error, {assert, _}, ?assertEqualWithDelta(0.0, 0.1, 0.01)),
    %% With comment
    ok = ?assertEqualWithDelta(3.14, 3.14159, 0.01, "pi approximation").

assert_comparison_macros_preserve_error_info(_Config) ->
    %% Verify that comparison macros preserve the parse transform's
    %% enhanced error output (the "Because:" clause).
    %% The error_info must use format_comparison_error which generates
    %% the "Because: X > Y" output showing evaluated values.
    X = 5,
    Y = 10,
    try
        ?assertGreaterThan(X, Y),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            [{_M, _F, _Args, Info} | _] = Stacktrace,
            ErrorInfo = proplists:get_value(error_info, Info),
            %% Verify error_info exists and uses comparison format
            #{cause := Cause, module := wa_assert, function := format_comparison_error} = ErrorInfo,
            %% Verify comparison metadata is present (left, right, operator)
            #{left := 5, right := 10, operator := '>'} = Cause,
            ok
    end.

%%--------------------------------------------------------------------
%% Format Comment Tests
%%--------------------------------------------------------------------

maybe_format_comment(_Config) ->
    F = fun wa_assert:maybe_format_comment/1,
    %% Iolists (from io_lib:format) get flattened to strings
    ?assertEqual("value is 42", F(io_lib:format("value is ~p", [42]))),
    ?assertEqual("a and b", F(io_lib:format("~s and ~s", ["a", "b"]))),
    ?assertEqual("no args", F(io_lib:format("no args", []))),
    ?assertEqual("café", F(io_lib:format("caf~ts", ["é"]))),
    ?assertEqual("3.14", F(io_lib:format("~.2f", [3.14159]))),
    %% Plain strings pass through (already flat)
    ?assertEqual("plain string", F("plain string")),
    ?assertEqual("", F("")),
    %% Pass-through cases (non-stringy inputs)
    PassThrough = [
        {"label", some_atom},
        {"~p", [42]},
        an_atom,
        42,
        #{reason => test_failed},
        [atom, 123, "mixed"],
        self(),
        {"a", "b", "c"}
    ],
    lists:foreach(fun(Input) -> ?assertEqual(Input, F(Input)) end, PassThrough),
    Ref = make_ref(),
    ?assertEqual(Ref, F(Ref)).

format_comment_integration(_Config) ->
    %% assertEqual with io_lib:format
    try
        ?assertEqual(expected(), actual(), io_lib:format("got ~p", [actual()])),
        error(expected_assertion_failure)
    catch
        error:{assertEqual, P1} -> ?assertEqual("got 42", proplists:get_value(comment, P1))
    end,
    %% assertMatch with io_lib:format
    try
        ?assertMatch(#{key := _}, actual(#{}), io_lib:format("missing ~p", [key])),
        error(expected_assertion_failure)
    catch
        error:{assertMatch, P2} -> ?assertEqual("missing key", proplists:get_value(comment, P2))
    end,
    %% assert with io_lib:format
    try
        ?assert(actual(false), io_lib:format("failed ~p", [check])),
        error(expected_assertion_failure)
    catch
        error:{assert, P3} -> ?assertEqual("failed check", proplists:get_value(comment, P3))
    end,
    %% assertNotMatch with io_lib:format
    try
        ?assertNotMatch({ok, _}, {ok, 42}, io_lib:format("unexpected ~p", [ok])),
        error(expected_assertion_failure)
    catch
        error:{assertNotMatch, P4} -> ?assertEqual("unexpected ok", proplists:get_value(comment, P4))
    end,
    %% assertNot with io_lib:format
    try
        ?assertNot(true, io_lib:format("got ~p", [true])),
        error(expected_assertion_failure)
    catch
        error:{assert, P5} -> ?assertEqual("got true", proplists:get_value(comment, P5))
    end.

%%--------------------------------------------------------------------
%% Intermediate Values Tests
%%--------------------------------------------------------------------

%% Verifies intermediate values are captured for arithmetic, function calls,
%% and nested expressions like ceil(Size * 35 / 100).
assert_intermediates_capture(_Config) ->
    %% Arithmetic expressions
    Size1 = 1000,
    Value1 = 500,
    try
        ?assert(Value1 > Size1 * 0.6),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace1 ->
            Intermediates1 = get_intermediates(Stacktrace1),
            ?assertMatch([_], Intermediates1),
            ?assert(lists:member(600.0, intermediate_values(Intermediates1))),
            [{Key1, _}] = Intermediates1,
            ?assertEqual("Size1 * 0.6", Key1),
            %% Verify no scientific notation in expression key
            ?assertEqual(nomatch, string:find(Key1, "e-")),
            ?assertEqual(nomatch, string:find(Key1, "e+"))
    end,
    %% Function calls
    Items = [],
    try
        ?assert(length(Items) > 0),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace2 ->
            Intermediates2 = get_intermediates(Stacktrace2),
            ?assert(has_intermediate("length(Items)", Intermediates2)),
            ?assertEqual(0, get_intermediate("length(Items)", Intermediates2))
    end,
    try
        ?assert(lists:nth(2, [a, b, c]) =:= x),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace3 ->
            Intermediates3 = get_intermediates(Stacktrace3),
            ?assert(has_intermediate("lists:nth(2, [a, b, c])", Intermediates3)),
            ?assertEqual(b, get_intermediate("lists:nth(2, [a, b, c])", Intermediates3))
    end,
    %% Combined arithmetic and function calls
    Size2 = 1000,
    Items2 = [a, b, c],
    try
        ?assert(length(Items2) * 100 > Size2 div 2),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace4 ->
            Intermediates4 = get_intermediates(Stacktrace4),
            ?assert(has_intermediate("length(Items2)", Intermediates4)),
            ?assertEqual(3, get_intermediate("length(Items2)", Intermediates4)),
            Values4 = intermediate_values(Intermediates4),
            ?assert(lists:member(3, Values4)),
            ?assert(lists:member(300, Values4)),
            ?assert(lists:member(500, Values4))
    end,
    %% Nested function calls with arithmetic: ceil(Size * 0.35)
    %% Also verifies float formatting in expression keys (no scientific notation)
    Size3 = 1000,
    Value3 = 200,
    try
        ?assert(Value3 > ceil(Size3 * 0.35)),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace5 ->
            Intermediates5 = get_intermediates(Stacktrace5),
            ?assert(has_intermediate("Size3 * 0.35", Intermediates5)),
            ?assertNot(has_intermediate("Size3 * 3.49999999999999977796e-1", Intermediates5)),
            Values5 = intermediate_values(Intermediates5),
            ?assert(lists:member(350.0, Values5)),
            ?assert(lists:member(350, Values5))
    end.

assert_simple_comparison_no_intermediates(_Config) ->
    X = 5,
    Y = 10,
    try
        ?assert(X > Y),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            ?assertEqual([], get_intermediates(Stacktrace))
    end.

%% Expressions with local bindings (lambdas, list comprehensions) are excluded
%% from intermediate extraction, but enclosing function calls are still captured.
assert_excludes_local_bindings(_Config) ->
    %% Lambda bodies excluded
    Items1 = [1, 2, 3],
    try
        ?assert(lists:any(fun(X) -> X * 2 > 10 end, Items1)),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace1 ->
            Intermediates1 = get_intermediates(Stacktrace1),
            ?assertMatch([_], Intermediates1),
            ?assert(has_intermediate("lists:any(fun (X) -> X * 2 > 10 end, Items1)", Intermediates1)),
            ?assertNot(get_intermediate("lists:any(fun (X) -> X * 2 > 10 end, Items1)", Intermediates1))
    end,
    %% List comprehension bodies excluded
    Items2 = [1, 2, 3],
    try
        ?assert(lists:sum([X * 2 || X <- Items2]) > 100),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace2 ->
            Intermediates2 = get_intermediates(Stacktrace2),
            ?assertMatch([_], Intermediates2),
            ?assertEqual(12, get_intermediate("lists:sum([X * 2 || X <- Items2])", Intermediates2))
    end.

%% Edge cases that must not crash the parse transform.
assert_edge_cases_no_crash(_Config) ->
    ?assert(lists:member(a, [_X = a, b, c])),
    ?assert(true),
    ?assert(42 =:= 42),
    ?assert(foo =:= foo),
    X = 5,
    Y = 5,
    ?assert(X =:= Y).

%% Nested calls must be evaluated exactly once (children-first extraction order).
assert_nested_calls_evaluated_once(_Config) ->
    put(call_count, 0),
    ?assert(length(counted_val([1, 2, 3])) =:= 3),
    ?assertEqual(1, get(call_count)).

%% Multiple identical calls each get their own variable.
assert_multiple_identical_calls(_Config) ->
    put(call_count, 0),
    try
        ?assert({counted_val(1), counted_val(1)} =:= {1, 2}),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            ?assertEqual(2, get(call_count)),
            ?assertMatch([_, _], get_intermediates(Stacktrace))
    end.

%% Intermediates on both sides of comparison get unique variables.
assert_counter_chaining_across_comparison(_Config) ->
    put(call_count, 0),
    try
        ?assert(counted_val(5) > counted_val(10)),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Intermediates = get_intermediates(Stacktrace),
            ?assertEqual(2, get(call_count)),
            ?assertMatch([_, _], Intermediates),
            Values = intermediate_values(Intermediates),
            ?assert(lists:member(5, Values)),
            ?assert(lists:member(10, Values))
    end.

%% All nesting levels extracted, inner first.
assert_deeply_nested_calls(_Config) ->
    try
        ?assert(outer(middle(inner(42))) =:= wrong),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Intermediates = get_intermediates(Stacktrace),
            ?assertEqual(3, length(Intermediates)),
            ?assert(has_intermediate("inner(42)", Intermediates)),
            ?assert(has_intermediate("middle(inner(42))", Intermediates)),
            ?assert(has_intermediate("outer(middle(inner(42)))", Intermediates))
    end.

%% Mixed arithmetic and function calls all extracted.
assert_mixed_arithmetic_and_calls(_Config) ->
    try
        ?assert(foo(1) + bar(2) * baz(3) > 1000),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Values = intermediate_values(get_intermediates(Stacktrace)),
            ?assert(lists:member(1, Values)),
            ?assert(lists:member(2, Values)),
            ?assert(lists:member(3, Values)),
            ?assert(lists:member(6, Values)),
            ?assert(lists:member(7, Values))
    end.

%% Pure function repeated: both extracted, display may dedupe same values.
assert_pure_function_repeated(_Config) ->
    X = [a, b, c],
    try
        ?assert(length(X) + length(X) > 100),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Intermediates = get_intermediates(Stacktrace),
            ?assertEqual(3, length(Intermediates)),
            ?assertEqual([3, 3, 6], intermediate_values(Intermediates))
    end.

%%--------------------------------------------------------------------
%% Formatting Output Tests
%%--------------------------------------------------------------------

format_where(_Config) ->
    ?assertEqual("", wa_assert:format_where(#{}, [])),
    PinsResult = wa_assert:format_where(#{'X' => 5, 'Y' => 10}, []),
    ?assert(is_list(string:find(PinsResult, "Where:"))),
    ?assert(is_list(string:find(PinsResult, "'X': 5"))),
    ?assert(is_list(string:find(PinsResult, "'Y': 10"))),
    IntResult = wa_assert:format_where(#{}, [{"length(X)", 3}, {"length(X) * 2", 6}]),
    ?assert(is_list(string:find(IntResult, "Where:"))),
    %% Intermediates should appear in the order they were passed
    [BeforeInt1, AfterInt1] = string:split(IntResult, "'length(X)': 3", leading),
    ?assertEqual(nomatch, string:find(BeforeInt1, "'length(X) * 2': 6")),
    ?assertNotEqual(nomatch, string:find(AfterInt1, "'length(X) * 2': 6")),
    BothResult = wa_assert:format_where(#{'X' => [1, 2, 3]}, [{"length(X)", 3}]),
    ?assert(is_list(string:find(BothResult, "Where:"))),
    %% Pins come before intermediates
    [BeforePin, AfterPin] = string:split(BothResult, "'X': [1,2,3]", leading),
    ?assertEqual(nomatch, string:find(BeforePin, "'length(X)': 3")),
    ?assertNotEqual(nomatch, string:find(AfterPin, "'length(X)': 3")).

%% Verifies error formatting for comparison errors (with pins and intermediates)
%% and generic errors.
format_error_output(_Config) ->
    %% Comparison error with pins
    X = 5,
    Y = 10,
    try
        ?assert(X > Y),
        error(expected_assertion_failure)
    catch
        error:{assert, _} = E1:Stacktrace1 ->
            #{reason := Reason1} = wa_assert:format_comparison_error(E1, Stacktrace1),
            ReasonStr1 = chardata_to_list(Reason1),
            ?assert(is_list(string:find(ReasonStr1, "X > Y"))),
            ?assert(is_list(string:find(ReasonStr1, "Where:"))),
            ?assert(is_list(string:find(ReasonStr1, "'X': 5"))),
            ?assert(is_list(string:find(ReasonStr1, "'Y': 10"))),
            ?assert(is_list(string:find(ReasonStr1, "Because:")))
    end,
    %% Comparison error with intermediates
    Size = 1000,
    Value = 500,
    try
        ?assert(Value > Size div 2),
        error(expected_assertion_failure)
    catch
        error:{assert, _} = E2:Stacktrace2 ->
            #{reason := Reason2} = wa_assert:format_comparison_error(E2, Stacktrace2),
            ReasonStr2 = chardata_to_list(Reason2),
            ?assert(is_list(string:find(ReasonStr2, "Where:"))),
            ?assert(is_list(string:find(ReasonStr2, "'Size': 1000"))),
            ?assert(is_list(string:find(ReasonStr2, "'Value': 500"))),
            ?assert(is_list(string:find(ReasonStr2, "500")))
    end,
    %% Generic error with intermediates
    Items = [a, b],
    try
        ?assert(length(Items) > 5),
        error(expected_assertion_failure)
    catch
        error:{assert, _} = E3:Stacktrace3 ->
            #{reason := Reason3} = wa_assert:format_generic_error(E3, Stacktrace3),
            ReasonStr3 = chardata_to_list(Reason3),
            ?assert(is_list(string:find(ReasonStr3, "Where:"))),
            ?assert(is_list(string:find(ReasonStr3, "'length(Items)': 2")))
    end.

format_repeated_calls_output(_Config) ->
    %% Impure function - each call produces different value, both appear
    put(call_count, 0),
    try
        ?assert({impure_counter(), impure_counter()} =:= {0, 0}),
        error(expected_assertion_failure)
    catch
        error:{assert, _} = E1:Stacktrace1 ->
            ?assertEqual(2, get(call_count)),
            #{reason := Reason1} = wa_assert:format_comparison_error(E1, Stacktrace1),
            ReasonStr1 = chardata_to_list(Reason1),
            ?assert(is_list(string:find(ReasonStr1, "'impure_counter()': 1"))),
            ?assert(is_list(string:find(ReasonStr1, "'impure_counter()': 2")))
    end,
    %% Pure function - duplicate mappings (same key+value) deduplicated
    X = [a, b, c],
    try
        ?assert(length(X) + length(X) > 100),
        error(expected_assertion_failure)
    catch
        error:{assert, _} = E2:Stacktrace2 ->
            #{reason := Reason2} = wa_assert:format_generic_error(E2, Stacktrace2),
            ReasonStr2 = chardata_to_list(Reason2),
            Pattern = "'length(X)': 3",
            First = string:find(ReasonStr2, Pattern),
            ?assert(is_list(First)),
            %% No second occurrence
            Rest = string:slice(First, string:length(Pattern)),
            ?assertEqual(nomatch, string:find(Rest, Pattern))
    end.

%%--------------------------------------------------------------------
%% Variable Name Collision Regression Test
%%
%% The parse transform generates temporary variables (Intermediate__<line>_<N>)
%% for each assertion. If names collide, the Erlang compiler rejects the module,
%% so successful compilation of this test is itself the primary assertion.
%%--------------------------------------------------------------------

variable_collision_regression(_Config) ->
    %% Multiple comparison and generic assertions in same scope
    X = 5,
    Y = 10,
    Z = 15,
    List = [1, 2, 3],
    ?assert(X < Y),
    ?assert(Y < Z),
    ?assert(X < Z),
    ?assert(length(List) =:= 3),
    ?assert(X + Y =:= 15),
    ?assert(lists:sum(List) =:= 6),
    %% Assertions alongside list comprehensions
    Doubled = [V * 2 || V <- List],
    ?assert(length(Doubled) =:= 3),
    ?assert(lists:sum(Doubled) =:= 12),
    %% Assertions inside fun bodies and nested funs
    Outer = fun(A) ->
        ?assert(A > 0),
        Inner = fun(B) ->
            ?assert(B > A),
            ?assert(B < 100),
            ok
        end,
        ?assert(A < 50),
        Inner(A + 10)
    end,
    ok = Outer(5),
    ok = Outer(20).

format_intermediate_float_short_form(_Config) ->
    Intermediates = [{"ByteSize * 0.15", 1904 * 0.15}],
    Result = wa_assert:format_where(#{}, Intermediates),
    ?assert(is_list(string:find(Result, "285.6"))),
    ?assertEqual(nomatch, string:find(Result, "285.5999999")).

%%--------------------------------------------------------------------
%% Short-Circuit Safety Tests
%%--------------------------------------------------------------------

assert_short_circuit_rhs_not_eagerly_evaluated(_Config) ->
    %% orelse: RHS not evaluated when LHS is true
    RegRet = ok,
    ?assert(RegRet =:= ok orelse element(1, RegRet) =:= ok),
    ?assert(true orelse this_crashes() =:= ok),
    %% andalso: RHS not evaluated when LHS is false
    X = not_a_list,
    ?assertNot(is_list(X) andalso hd(X) =:= first),
    ?assertNot(false andalso this_crashes() =:= ok).

-spec this_crashes() -> no_return().
this_crashes() -> error(should_not_be_evaluated).

assert_short_circuit_nested(_Config) ->
    X = ok,
    Y = not_a_list,
    ?assert(X =:= ok orelse (is_list(Y) andalso hd(Y) =:= first)).

assert_short_circuit_nested_in_call(_Config) ->
    %% When short-circuit is nested inside a non-short-circuit expression
    %% (e.g. a function call), no intermediates are extracted at all.
    X = 0,
    try
        ?assert(foo(X > 0 andalso X < 10) =:= true),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Intermediates = get_intermediates(Stacktrace),
            ?assertEqual([], Intermediates)
    end.

assert_short_circuit_rhs_intermediates(_Config) ->
    %% andalso: when LHS is true, RHS is evaluated and its intermediates are captured.
    Size = 1000,
    Value = 200,
    try
        ?assert(Value > floor(Size * 0.15) andalso Value < ceil(Size * 0.05)),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace1 ->
            Intermediates1 = get_intermediates(Stacktrace1),
            ?assert(has_intermediate("Size * 0.15", Intermediates1)),
            ?assert(has_intermediate("floor(Size * 0.15)", Intermediates1)),
            ?assert(has_intermediate("Size * 0.05", Intermediates1)),
            ?assert(has_intermediate("ceil(Size * 0.05)", Intermediates1)),
            ?assertEqual(50.0, get_intermediate("Size * 0.05", Intermediates1)),
            ?assertEqual(50, get_intermediate("ceil(Size * 0.05)", Intermediates1))
    end,
    %% orelse: when LHS is false, RHS is evaluated and intermediates captured.
    try
        ?assert(Value < floor(Size * 0.05) orelse Value > ceil(Size * 0.95)),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace2 ->
            Intermediates2 = get_intermediates(Stacktrace2),
            ?assert(has_intermediate("Size * 0.05", Intermediates2)),
            ?assert(has_intermediate("floor(Size * 0.05)", Intermediates2)),
            ?assert(has_intermediate("Size * 0.95", Intermediates2)),
            ?assert(has_intermediate("ceil(Size * 0.95)", Intermediates2))
    end.

assert_short_circuit_rhs_skipped_no_intermediates(_Config) ->
    %% When short-circuit skips the RHS, no RHS intermediates are captured.
    Size = 1000,
    Value = -1,
    try
        ?assert(Value > floor(Size * 0.15) andalso Value < ceil(Size * 0.35)),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Intermediates = get_intermediates(Stacktrace),
            ?assert(has_intermediate("Size * 0.15", Intermediates)),
            ?assertNot(has_intermediate("Size * 0.35", Intermediates))
    end.

assert_short_circuit_rhs_crash_preserved(_Config) ->
    %% When the RHS crashes legitimately, the exception propagates cleanly.
    X = [1, 2, 3],
    ?assertException(
        error,
        badarith,
        ?assert(length(X) > 0 andalso 1 / crash_divisor(X) > 0)
    ).

assert_short_circuit_nested_intermediates(_Config) ->
    %% A andalso B andalso C: all three levels should capture intermediates.
    %% Parsed as A andalso (B andalso C) due to right-associativity.
    X = [1, 2, 3, 4, 5],
    try
        ?assert(length(X) > 0 andalso length(X) > 10 andalso length(X) > 100),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Intermediates = get_intermediates(Stacktrace),
            Keys = [K || {K, _} <- Intermediates],
            ?assertEqual(["length(X)"], lists:usort(Keys)),
            ?assertEqual(5, get_intermediate("length(X)", Intermediates))
    end.

assert_short_circuit_mixed_operators(_Config) ->
    %% Mixed andalso/orelse: A andalso B orelse C
    %% Parsed as (A andalso B) orelse C due to precedence.
    %% A=true, B=false => (A andalso B)=false => C evaluated.
    X = [1, 2, 3],
    try
        ?assert(length(X) > 0 andalso length(X) > 10 orelse length(X) > 100),
        error(expected_assertion_failure)
    catch
        error:{assert, _}:Stacktrace ->
            Intermediates = get_intermediates(Stacktrace),
            ?assert(has_intermediate("length(X)", Intermediates)),
            ?assertEqual(3, get_intermediate("length(X)", Intermediates))
    end.

%%--------------------------------------------------------------------
%% Double-Bind Regression Test
%%--------------------------------------------------------------------

%% Verifies that Expr and Pattern arguments containing variable bindings
%% do not cause double-binding warnings, as each is pasted only once.
assert_match_expr_with_bindings(_Config) ->
    %% Expr that binds a variable via case
    ?assertMatch(
        {ok, _},
        case 1 of
            X -> {ok, X}
        end
    ),
    %% Expr that binds a variable via begin block
    ?assertMatch({ok, _}, begin
        Y = 1,
        {ok, Y}
    end),
    %% assertNotMatch with binding Expr
    ?assertNotMatch(
        {error, _},
        case 1 of
            Z -> {ok, Z}
        end
    ),
    ok.

%%--------------------------------------------------------------------
%% Internal Helpers
%%--------------------------------------------------------------------
-spec actual() -> integer().
actual() -> 42.
-spec expected() -> integer().
expected() -> 24.

-spec actual(X) -> A when X :: A.
actual(X) -> X.

-spec actual_list() -> [integer()].
actual_list() -> [1, 2, 3, 4, 5].
-spec expected_list() -> [integer()].
expected_list() -> [1, 5, 3, 2, 4].

-spec counted_val(X) -> A when X :: A.
counted_val(X) ->
    put(call_count, get(call_count) + 1),
    X.

-spec impure_counter() -> integer().
impure_counter() ->
    Count = get(call_count) + 1,
    put(call_count, Count),
    Count.

-spec inner(X) -> A when X :: A.
inner(X) -> X.
-spec middle(X) -> A when X :: A.
middle(X) -> X.
-spec outer(X) -> A when X :: A.
outer(X) -> X.

-spec foo(X) -> A when X :: A.
foo(X) -> X.
-spec bar(X) -> A when X :: A.
bar(X) -> X.
-spec baz(X) -> A when X :: A.
baz(X) -> X.

-spec crash_divisor(X) -> integer() when X :: [integer()].
crash_divisor(X) -> length(X) - 3.

%% The value stays term() because wa_assert's intermediates() alias is module-private and cannot be named here.
-spec get_intermediates(Stacktrace) -> [{string(), term()}] when Stacktrace :: erlang:stacktrace().
get_intermediates(Stacktrace) ->
    [{_M, _F, _Args, Info} | _] = Stacktrace,
    ErrorInfo = proplists:get_value(error_info, Info),
    #{cause := Cause} = ErrorInfo,
    maps:get(intermediates, Cause, []).

-spec get_intermediate(Key, Intermediates) -> term() when
    Key :: string(),
    Intermediates :: [{string(), term()}].
get_intermediate(Key, Intermediates) ->
    proplists:get_value(Key, Intermediates).

-spec has_intermediate(Key, Intermediates) -> boolean() when
    Key :: string(),
    Intermediates :: [{string(), term()}].
has_intermediate(Key, Intermediates) ->
    proplists:is_defined(Key, Intermediates).

-spec intermediate_values(Intermediates) -> [term()] when Intermediates :: [{string(), term()}].
intermediate_values(Intermediates) ->
    [V || {_, V} <- Intermediates].

-spec chardata_to_list(CharData) -> string() when CharData :: unicode:chardata().
chardata_to_list(CharData) ->
    case unicode:characters_to_list(CharData) of
        List when is_list(List) -> List;
        {error, _, _} -> [];
        {incomplete, _, _} -> []
    end.
