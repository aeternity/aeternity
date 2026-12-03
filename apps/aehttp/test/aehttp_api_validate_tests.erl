-module(aehttp_api_validate_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("aehttp/include/aehttp_spec.hrl").

%% The API handlers fetch the validator and the spec in init/2, for every request.
fetch_does_not_grow_request_heap_test_() ->
    {timeout, 60,
     fun() ->
             _ = application:load(yamerl), %% yamerl_constr reads its app env
             _ = aehttp_api_validate:validator(?OAS3),
             {GrownBytes, ValidatorBytes} =
                 in_new_process(
                   fun() ->
                           {memory, M0} = process_info(self(), memory),
                           V = aehttp_api_validate:validator(?OAS3),
                           _ = aehttp_api_validate:json_spec(?OAS3),
                           {memory, M1} = process_info(self(), memory),
                           {M1 - M0, erts_debug:flat_size(V) * erlang:system_info(wordsize)}
                   end),
             ?assertMatch(G when G < ValidatorBytes div 10, GrownBytes)
     end}.

in_new_process(Fun) ->
    {Pid, MRef} = spawn_monitor(fun() -> exit({result, Fun()}) end),
    receive {'DOWN', MRef, process, Pid, Reason} -> {result, Result} = Reason, Result end.
