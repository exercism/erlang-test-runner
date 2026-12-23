-module(crash_tests).

-include_lib("eunit/include/eunit.hrl").

'1_divide_test_'() ->
    {"divides", ?_assertEqual(2, crash:divide(4, 2))}.

'2_divide_by_zero_test_'() ->
    {"runtime error", ?_assertEqual(0, crash:divide(4, 0))}.

'3_exit_test_'() ->
    {"exit", ?_assertEqual(ok, crash:stop())}.

'4_throw_test_'() ->
    {"throw", ?_assertEqual(ok, crash:throws())}.

'5_undefined_function_test_'() ->
    {"undefined function", ?_assertEqual(ok, crash:missing())}.

'6_assertion_test_'() ->
    {"failed assertion", ?_assertEqual(3, crash:divide(4, 2))}.

'7_setup_test_'() ->
    Result = crash:divide(4, 0),
    {"crash before the assertion", ?_assertEqual(0, Result)}.
