-module('unfinished_flow_sequence_value_eos').

-include_lib("eunit/include/eunit.hrl").

-define(FILENAME, "test/parsing/" ?MODULE_STRING ".yaml").

single_test_() ->
    ?_assertThrow(
      {yamerl_exception, [
          {yamerl_parsing_error,error,
            "Unfinished flow collection",
            _,_,unfinished_flow_collection,
            _,
            []}]},
      yamerl_parser:file(?FILENAME)
    ).
