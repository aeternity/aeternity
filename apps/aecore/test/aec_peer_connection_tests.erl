%%%-------------------------------------------------------------------
%%% @copyright (C) 2026, Aeternity Anstalt
%%%-------------------------------------------------------------------

-module(aec_peer_connection_tests).

-include_lib("eunit/include/eunit.hrl").

-define(TEST_MODULE, aec_peer_connection).

-define(PEER, <<1:256>>).
-define(MIB, 1048576).
-define(DEFAULT_MAX_SYNC_MESSAGE_SIZE, (256 * ?MIB)).
%% Largest fragment payload: Noise packet - length prefix - fragment header - MAC.
-define(FRAGMENT_PAYLOAD, (16#FFFF - 2 - 6 - 16)).
-define(BENEFICIARY, <<"ak_tjnw1KcmnwfqXvhtGa9GRjanbHM3t6PmEWEWtNMM3ouvNKRu5">>).

deserialize_tx_test_() ->
    [{"A well-formed serialized signed tx deserializes successfully",
      fun() ->
              #{ public := Pubkey, secret := Privkey } = enacl:sign_keypair(),
              {ok, SpendTx} = make_spend_tx(Pubkey),
              Signed = aec_test_utils:sign_tx(SpendTx, Privkey),
              Bin = aetx_sign:serialize_to_binary(Signed),
              ?assertEqual({true, Signed}, ?TEST_MODULE:deserialize_tx(Bin))
      end},
     {"A malformed binary is dropped instead of raising",
      fun() ->
              ?assertEqual(false, ?TEST_MODULE:deserialize_tx(<<"not a valid signed tx">>))
      end},
     {"One malformed entry does not prevent deserializing the rest of a batch",
      fun() ->
              #{ public := Pubkey, secret := Privkey } = enacl:sign_keypair(),
              {ok, SpendTx} = make_spend_tx(Pubkey),
              Signed = aec_test_utils:sign_tx(SpendTx, Privkey),
              Bin = aetx_sign:serialize_to_binary(Signed),
              Batch = [Bin, <<"garbage">>, Bin],
              ?assertEqual([Signed, Signed], lists:filtermap(fun ?TEST_MODULE:deserialize_tx/1, Batch))
      end}
    ].

%% The tx gossip wire message is pre-encoded once and pushed to every peer
%% verbatim, so it must be a complete, self-describing message - the same shape
%% the receive path in handle_message/2 expects. If this regresses to the inner
%% tx only, gossiped txs stop parsing.
gossip_serialize_tx_test_() ->
    [{"Produces a tagged txs message that round-trips back to the signed tx",
      fun() ->
              #{ public := Pubkey, secret := Privkey } = enacl:sign_keypair(),
              {ok, SpendTx} = make_spend_tx(Pubkey),
              Signed = aec_test_utils:sign_tx(SpendTx, Privkey),

              <<Tag:16, Payload/binary>> = ?TEST_MODULE:gossip_serialize_tx(Signed),
              ?assertEqual(aec_peer_messages:tag(txs), Tag),

              {txs, _Vsn, #{ txs := [SerTx] }} =
                  aec_peer_messages:deserialize(Tag, Payload),
              ?assertEqual({true, Signed}, ?TEST_MODULE:deserialize_tx(SerTx))
      end},
     {"Is byte-identical across calls, so one encoding can serve every peer",
      fun() ->
              #{ public := Pubkey, secret := Privkey } = enacl:sign_keypair(),
              {ok, SpendTx} = make_spend_tx(Pubkey),
              Signed = aec_test_utils:sign_tx(SpendTx, Privkey),
              ?assertEqual(?TEST_MODULE:gossip_serialize_tx(Signed),
                           ?TEST_MODULE:gossip_serialize_tx(Signed))
      end}
    ].

%% Coverage for the ping-version negotiation that only ever takes a real
%% "downgrade" branch when talking to an older peer (aest_peers_SUITE's
%% test_old_peer_discovery is the only place that exercises this against a
%% real historical binary; this covers the same policy without needing one).
use_latest_common_ping_version_test_() ->
    [{"Negotiates down to the only version an older peer advertises",
      fun() ->
              PingObj = #{versions => [#{protocol => <<"ping">>, vsns => [1]}]},
              #{use_ping_vsn := Vsn} = ?TEST_MODULE:use_latest_common_ping_version(#{}, PingObj),
              ?assertEqual(1, Vsn)
      end},
     {"Picks the latest version both sides support",
      fun() ->
              PingObj = #{versions => [#{protocol => <<"ping">>, vsns => [1, 2]}]},
              #{use_ping_vsn := Vsn} = ?TEST_MODULE:use_latest_common_ping_version(#{}, PingObj),
              ?assertEqual(2, Vsn)
      end}
    ].

%% -- Fragmented messages ------------------------------------------------------
%%
%% Frames come from the production sender (send_gossip) and go through the
%% production receiver (handle_info/2); only a dishonest peer's frames are
%% crafted here.

fragment_test_() ->
    %% A process per case: the reassembly timers a case leaves running die
    %% with it instead of firing into a later test.
    {foreach, fun mock_connection/0, fun unmock_connection/1,
     [{spawn, {timeout, 60, Case}} || Case <- fragment_cases()]}.

fragment_cases() ->
    [{"A generation over the regular limit is accepted only as the response to our request",
      fun generation_response/0},
     {"Tx pool responses over the regular limit are accepted for our sync",
      fun tx_pool_responses/0},
     {"Tx pool requests over the regular limit are served only to an accepted sync",
      fun tx_pool_requests/0},
     {"An accepted incoming tx pool sync lifts the limit until it finishes",
      fun tx_pool_incoming_sync/0},
     {"Gossip up to the regular limit needs no request",
      fun regular_gossip/0},
     {"The limits at the boundary",
      fun limit_boundaries/0},
     {"Reassembled data is never read as a fragment",
      fun nested_fragments/0},
     {"Nothing gets between the fragments of a message",
      fun interleaved_message/0},
     {"Malformed fragment sequences are rejected",
      fun malformed_fragments/0},
     {"Fragments before the first ping are dropped",
      fun fragments_before_ping/0},
     {"A message over the limit is read past under the same rules",
      fun read_past_rules/0},
     {"An unfinished message times out",
      fun unfinished_message/0}].

generation_response() ->
    {KB, MBs} = generation(20, 250000),
    Rsp = response(generation, #{ key_block => aec_blocks:serialize_to_binary(KB),
                                  micro_blocks => [aec_blocks:serialize_to_binary(B) || B <- MBs],
                                  forward => true }),
    Frames = frames(Rsp),
    ?assert(length(Frames) > max_fragments(?MIB)),
    dropped(feed(conn(), [hd(Frames)])),
    read_past(conn(), Frames),
    {Ref, S} = request(conn(), {get_generation, [<<0:256>>, forward]}),
    {noreply, S1} = feed(S, Frames),
    ?assertEqual({ok, KB, MBs, forward}, reply(Ref)),
    ?assertEqual(#{}, maps:get(requests, S1)).

tx_pool_responses() ->
    %% An unfold response with 100,000 keys ...
    Unfolds = key_unfolds(100000),
    URsp = response(txps_unfold, #{ unfolds => Unfolds }),
    read_past(conn(), frames(URsp)),
    {Ref1, S1} = request(conn(), {tx_pool, [sync_unfold, []]}),
    {noreply, S2} = feed(S1, frames(URsp)),
    ?assertEqual({ok, Unfolds}, reply(Ref1)),
    %% ... and the txs of a sync_get.
    Txs = [random_spend(N, 100000) || N <- lists:seq(1, 30)],
    TRsp = response(txs, #{ txs => [aetx_sign:serialize_to_binary(T) || T <- Txs] }),
    ?assert(byte_size(TRsp) > ?MIB),
    {Ref2, S3} = request(S2, {tx_pool, [sync_get, []]}),
    {noreply, _} = feed(S3, frames(TRsp)),
    ?assertEqual({ok, Txs}, reply(Ref2)).

tx_pool_requests() ->
    Hashes = hashes(100000),
    Get = frames(msg(txps_get, #{ tx_hashes => Hashes })),
    Unfold = frames(msg(txps_unfold, #{ unfolds => node_unfolds(100000) })),
    %% aec_tx_pool_sync is not running: no sync was accepted.
    ?assertEqual(false, aec_tx_pool_sync:is_incoming(?PEER)),
    read_past(conn(), Get),
    read_past(conn(), Unfold),
    Self = self(),
    meck:new(aec_tx_pool_sync, [passthrough]),
    try
        meck:expect(aec_tx_pool_sync, is_incoming, fun(?PEER) -> true end),
        meck:expect(aec_tx_pool_sync, sync_get,
                    fun(?PEER, Hs) -> Self ! {served_get, Hs}, {ok, []} end),
        meck:expect(aec_tx_pool_sync, sync_unfold,
                    fun(?PEER, Us) -> Self ! {served_unfold, length(Us)}, {ok, []} end),
        {noreply, S1} = feed(conn(), Get),
        ?assertEqual(Hashes, receive {served_get, Hs} -> Hs after 0 -> none end),
        ?assertMatch([_], sent()),
        {noreply, _} = feed(S1, Unfold),
        ?assertEqual(100000, receive {served_unfold, N} -> N after 0 -> none end),
        ?assertMatch([_], sent())
    after
        meck:unload(aec_tx_pool_sync)
    end.

tx_pool_incoming_sync() ->
    meck:new(aec_db, [passthrough, no_history]),
    meck:expect(aec_db, fold_mempool, fun(_F, Acc) -> Acc end),
    meck:expect(aec_db, get_signed_tx, fun(_) -> error(not_found) end),
    {ok, Server} = aec_tx_pool_sync:start_link(),
    try
        %% Few enough hashes for sync_get's call timeout, still over the limit.
        Get = frames(msg(txps_get, #{ tx_hashes => hashes(40000) })),
        ?assert(length(Get) > max_fragments(?MIB)),
        read_past(conn(), Get),
        {noreply, S1} = feed(conn(), [msg(txps_init, #{})]),
        ?assertEqual(true, aec_tx_pool_sync:is_incoming(?PEER)),
        ?assertMatch([_], sent()),
        {noreply, S2} = feed(S1, Get),
        ?assertMatch([_], sent()),
        {noreply, S3} = feed(S2, [msg(txps_finish, #{ done => true })]),
        ?assertMatch([_], sent()),
        _ = sys:get_state(Server),
        ?assertEqual(false, aec_tx_pool_sync:is_incoming(?PEER)),
        read_past(S3, Get)
    after
        unlink(Server),
        gen_server:stop(Server),
        meck:unload(aec_db)
    end.

regular_gossip() ->
    Frames = frames(msg(micro_block, #{ micro_block => crypto:strong_rand_bytes(900000),
                                        light => false })),
    ?assert(length(Frames) >= 2),
    ?assertMatch({noreply, _}, feed(conn(), Frames)),
    ?assertMatch({noreply, _}, feed(responder(3015), Frames)).

limit_boundaries() ->
    Reg = max_fragments(?MIB),
    Sync = max_fragments(?DEFAULT_MAX_SYNC_MESSAGE_SIZE),
    %% Real messages at the regular limit, in bytes and in fragments ...
    AtLimit = <<1:16, 0:(8 * (?MIB - 2))>>,
    ?assertEqual(Reg, length(frames(AtLimit))),
    ?assertMatch({noreply, _}, feed(conn(), frames(AtLimit))),
    ?assertMatch({noreply, _}, feed(conn(), frames(<<1:16, 0:(8 * (Reg * ?FRAGMENT_PAYLOAD - 2))>>))),
    kept(feed(conn(), [hd(frames(<<1:16, 0:(8 * (Reg * ?FRAGMENT_PAYLOAD - 2))>>))])),
    %% ... and one byte over it.
    dropped(feed(conn(), [hd(frames(<<1:16, 0:(8 * (Reg * ?FRAGMENT_PAYLOAD - 1))>>))])),
    {_, Gen} = request(conn(), {get_generation, [<<0:256>>, forward]}),
    {_, Pool} = request(conn(), {tx_pool, [sync_init]}),
    [ begin
          kept(feed(S, [frag(1, Sync, <<>>)])),
          dropped(feed(S, [frag(1, Sync + 1, <<>>)])),
          dropped(feed(S, [frag(1, 65535, <<>>)]))
      end || S <- [Gen, Pool] ],
    %% The other requests do not lift the limit.
    {_, Header} = request(conn(), {get_header_by_hash, [<<0:256>>]}),
    dropped(feed(Header, [frag(1, Reg + 1, <<>>)])),
    %% A sync limit configured below the regular one never lowers it ...
    with_env(sync_max_sync_message_size, 65536,
             fun() ->
                     kept(feed(Gen, [frag(1, Reg, <<>>)])),
                     dropped(feed(Gen, [frag(1, Reg + 1, <<>>)]))
             end),
    %% ... and a larger one raises it.
    Larger = max_fragments(512 * ?MIB),
    with_env(sync_max_sync_message_size, 512 * ?MIB,
             fun() ->
                     kept(feed(Gen, [frag(1, Larger, <<>>)])),
                     dropped(feed(Gen, [frag(1, Larger + 1, <<>>)]))
             end).

nested_fragments() ->
    %% A message within the regular limit that starts with fragment headers.
    Headers = binary:copy(<<0:16, 1:16, 17:16>>, 30),
    Outer = <<Headers/binary,
              (crypto:strong_rand_bytes(17 * ?FRAGMENT_PAYLOAD - byte_size(Headers)))/binary>>,
    Frames = frames(Outer),
    ?assertEqual(max_fragments(?MIB), length(Frames)),
    ?assertEqual({stopped, length(Frames)}, feed(conn(), Frames)),
    ?assertEqual(none, receive {noise, _, _} -> redelivered after 0 -> none end).

interleaved_message() ->
    {Ref, S0} = request(conn(), {get_generation, [<<0:256>>, forward]}),
    {noreply, S1} = feed(S0, [frag(1, 1025, crypto:strong_rand_bytes(?FRAGMENT_PAYLOAD))]),
    %% Not even an error response to the request being answered ...
    Err = <<(aec_peer_messages:tag(response)):16,
            (aec_peer_messages:serialize_response(generation, 1, {error, <<"x">>}))/binary>>,
    ?assertEqual({stopped, 1}, feed(S1, [Err])),
    ?assertEqual({error, disconnected}, reply(Ref)),
    %% ... nor any other message, nor a new first fragment.
    ?assertEqual({stopped, 1}, feed(S1, [msg(txps_finish, #{ done => true })])),
    ?assertEqual({stopped, 1}, feed(S1, [frag(1, 3, <<>>)])).

malformed_fragments() ->
    S = conn(),
    {noreply, S1} = feed(S, [frag(1, 4, <<"a">>)]),
    ?assertEqual({stopped, 1}, feed(S1, [frag(3, 4, <<>>)])),      % out of order
    ?assertEqual({stopped, 1}, feed(S1, [frag(2, 5, <<>>)])),      % count changed
    ?assertEqual({stopped, 1}, feed(S1, [frag(4, 4, <<>>)])),      % last without the rest
    ?assertEqual({stopped, 1}, feed(S, [frag(1, 1, <<>>)])),       % a single fragment
    ?assertEqual({stopped, 1}, feed(S, [frag(2, 3, <<>>)])),       % no first fragment
    ?assertEqual({stopped, 1}, feed(S, [<<0:16, 1:16>>])),         % truncated header
    %% A fragment over the largest a sender makes, first or later.
    TooLarge = <<0:(8 * (?FRAGMENT_PAYLOAD + 1))>>,
    ?assertEqual({stopped, 1}, feed(S, [frag(1, 3, TooLarge)])),
    ?assertEqual({stopped, 1}, feed(S1, [frag(2, 4, TooLarge)])),
    ?assertMatch({noreply, _}, feed(S, [frag(1, 3, <<0:(8 * ?FRAGMENT_PAYLOAD)>>)])),
    %% In order, the message is handled as soon as it is complete.
    {noreply, S2} = feed(S1, [frag(2, 4, <<"b">>), frag(3, 4, <<"c">>)]),
    {noreply, S3} = feed(S2, [frag(4, 4, <<"d">>)]),
    ?assertEqual(false, maps:is_key(fragments, S3)).

fragments_before_ping() ->
    %% An initiator may gossip before its ping goes out.
    Frames = frames(msg(micro_block, #{ micro_block => crypto:strong_rand_bytes(200000),
                                        light => false })),
    Unregistered = responder(no_port),
    ?assertEqual({noreply, Unregistered}, feed(Unregistered, Frames)),
    ?assertEqual({noreply, Unregistered}, feed(Unregistered, [frag(1, 65535, <<>>)])),
    kept(feed(responder(3015), [hd(Frames)])).

read_past_rules() ->
    M = max_fragments(?MIB) + 1,
    Frags = [frag(N, M, <<N:16>>) || N <- lists:seq(1, M)],
    {noreply, S1} = feed(conn(), lists:droplast(Frags)),
    ?assertMatch(#{ fragments := {M, _, none, dropped} }, S1),
    ?assertEqual({stopped, 1}, feed(S1, [msg(txps_finish, #{ done => true })])),
    ?assertEqual({stopped, 1}, feed(S1, [frag(1, M, <<>>)])),
    ?assertEqual({stopped, 1}, feed(S1, [frag(M, M + 1, <<>>)])),
    ?assertEqual({stopped, 1}, feed(S1, [frag(M + 1, M, <<>>)])),
    ?assertEqual({stopped, 1}, feed(S1, [frag(M, M, <<0:(8 * (?FRAGMENT_PAYLOAD + 1))>>)])),
    %% The last fragment ends it without anything being handled ...
    {noreply, S2} = feed(S1, [lists:last(Frags)]),
    ?assertEqual(false, maps:is_key(fragments, S2)),
    ?assertEqual([], sent()),
    %% ... and the connection carries on.
    {Ref, S3} = request(S2, {get_generation, [<<0:256>>, forward]}),
    {KB, MBs} = generation(4, 250000),
    Rsp = response(generation, #{ key_block => aec_blocks:serialize_to_binary(KB),
                                  micro_blocks => [aec_blocks:serialize_to_binary(B) || B <- MBs],
                                  forward => true }),
    {noreply, _} = feed(S3, frames(Rsp)),
    ?assertEqual({ok, KB, MBs, forward}, reply(Ref)).

unfinished_message() ->
    with_env(sync_fragment_timeout, 50,
             fun() ->
                     {noreply, S1} = feed(conn(), [frag(1, 3, <<>>)]),
                     Timeout = receive {timeout, _, fragment_timeout} = T -> T
                               after 2000 -> none
                               end,
                     ?assertMatch({timeout, _, fragment_timeout}, Timeout),
                     ?assertEqual({noreply, S1},
                                  ?TEST_MODULE:handle_info({timeout, make_ref(), fragment_timeout}, S1)),
                     ?assertMatch({stop, normal, _}, ?TEST_MODULE:handle_info(Timeout, S1)),
                     %% Neither a completed message nor a dropped one leaves a
                     %% timer behind.
                     {noreply, S2} = feed(conn(), [frag(1, 2, <<1:16>>), frag(2, 2, <<>>)]),
                     ?assertEqual(false, maps:is_key(fragments, S2)),
                     dropped(feed(conn(), [frag(1, 65535, <<>>)])),
                     ?assertEqual(none, receive {timeout, _, fragment_timeout} -> fired
                                        after 200 -> none
                                        end)
             end).

%% The mempool admits a tx too big for any block and nodes relay it (old
%% releases too), so its gossip must not cost the connection.
unminable_tx_gossip_test_() ->
    {setup, fun mempool_setup/0, fun mempool_teardown/1,
     fun({_, PK, SK}) ->
             {spawn, {timeout, 60,
                      {"An unminable tx from the mempool is gossiped over the regular limit and read past",
                       fun() -> unminable_tx_gossip(PK, SK) end}}}
     end}.

unminable_tx_gossip(PK, SK) ->
    Protocol = aec_hard_forks:protocol_effective_at_height(1),
    BlockGas = aec_governance:block_gas_limit(),
    Big = signed_spend(PK, SK, 1, 1200000),
    ?assert(aetx:gas_limit(aetx_sign:tx(Big), 1, Protocol) > BlockGas),
    ?assertEqual(ok, aec_tx_pool:push(Big)),
    {ok, [Pooled]} = aec_tx_pool:peek(infinity),
    Frames = frames(?TEST_MODULE:gossip_serialize_tx(Pooled)),
    ?assert(length(Frames) > max_fragments(?MIB)),
    read_past(conn(), Frames),
    read_past(responder(3015), Frames),
    %% A tx that fits a block still gets through.
    Small = signed_spend(PK, SK, 2, 250000),
    ?assert(aetx:gas_limit(aetx_sign:tx(Small), 1, Protocol) =< BlockGas),
    SmallFrames = frames(?TEST_MODULE:gossip_serialize_tx(Small)),
    ?assert(length(SmallFrames) >= 2),
    {noreply, S} = feed(conn(), SmallFrames),
    ?assertEqual(false, maps:is_key(fragments, S)),
    meck:wait(aec_tx_pool, push, [Small, tx_received], 5000),
    ?assertNot(meck:called(aec_tx_pool, push, [Pooled, tx_received])).

mempool_setup() ->
    ok = application:set_env(aecore, beneficiary, ?BENEFICIARY),
    application:ensure_started(gproc),
    ok = application:ensure_started(crypto),
    TmpKeysDir = aec_test_utils:aec_keys_setup(),
    #{ public := PK, secret := SK } = enacl:sign_keypair(),
    Accounts = [{PK, 1000000000000000000000}],
    aec_test_utils:start_chain_db(),
    aec_test_utils:mock_genesis_and_forks(Accounts),
    {GB, _} = aec_test_utils:genesis_block_with_state(Accounts),
    {ok, _} = aec_chain_state:insert_block(GB),
    aec_test_utils:mock_governance(),
    {ok, _} = aec_tx_pool_gc:start_link(),
    {ok, _} = aec_tx_pool:start_link(),
    meck:new(aec_jobs_queues),
    meck:expect(aec_jobs_queues, run, fun(_, F) -> F() end),
    meck:new(aec_tx_pool, [passthrough]),
    mock_connection(),
    {TmpKeysDir, PK, SK}.

mempool_teardown({TmpKeysDir, _, _}) ->
    unmock_connection(ok),
    meck:unload(aec_tx_pool),
    meck:unload(aec_jobs_queues),
    ok = aec_tx_pool:stop(),
    ok = aec_tx_pool_gc:stop(),
    aec_test_utils:unmock_governance(),
    aec_test_utils:unmock_genesis_and_forks(),
    aec_test_utils:stop_chain_db(),
    ok = aec_test_utils:aec_keys_cleanup(TmpKeysDir),
    ok = application:stop(gproc),
    ok = application:unset_env(aecore, beneficiary).

%% -- Helpers ------------------------------------------------------------------

mock_connection() ->
    meck:new(aec_peers, [passthrough]),
    meck:expect(aec_peers, connection_failed, fun(_, _) -> ok end),
    meck:new(enoise, [passthrough]),
    meck:expect(enoise, send, fun(Pid, Msg) -> Pid ! {sent, Msg}, ok end),
    meck:expect(enoise, close, fun(_) -> ok end),
    ok.

unmock_connection(_) ->
    meck:unload(enoise),
    meck:unload(aec_peers).

conn() ->
    #{ role => initiator, kind => permanent, r_pubkey => ?PEER, host => <<"peer">>,
       version => <<1:64>>, status => {connected, self()} }.

responder(no_port) -> (conn())#{ role => responder };
responder(Port)    -> (conn())#{ role => responder, port => Port }.

%% After a first fragment: buffered, with a timer ...
kept(Res) ->
    ?assertMatch({noreply, #{ fragments := {_, 1, TRef, [_]} }} when is_reference(TRef), Res).

%% ... or read past, holding nothing.
dropped(Res) ->
    ?assertMatch({noreply, #{ fragments := {_, 1, none, dropped} }}, Res).

%% A whole message read past: the connection stays, nothing is handled.
read_past(S, Frames) ->
    {noreply, S1} = feed(S, Frames),
    ?assertEqual(false, maps:is_key(fragments, S1)),
    ?assertEqual([], sent()).

%% What the production sender puts on the wire for a message.
frames(Msg) ->
    _ = sent(),
    {noreply, _} = ?TEST_MODULE:handle_cast({send_gossip, Msg}, #{ status => {connected, self()} }),
    sent().

sent() ->
    receive {sent, Frame} -> [Frame | sent()] after 0 -> [] end.

feed(S, Frames) ->
    feed(S, Frames, 1).

feed(S, [], _) ->
    {noreply, S};
feed(S, [F | Fs], I) ->
    case ?TEST_MODULE:handle_info({noise, sock, F}, S) of
        {noreply, S1}     -> feed(S1, Fs, I + 1);
        {stop, normal, _} -> {stopped, I}
    end.

%% A request of ours, made the way callers make it.
request(S, Req) ->
    Ref = make_ref(),
    {noreply, S1} = ?TEST_MODULE:handle_call(Req, {self(), Ref}, S),
    [_ | _] = sent(),
    {Ref, S1}.

reply(Ref) ->
    receive {Ref, Reply} -> Reply after 0 -> none end.

with_env(Key, Value, Fun) ->
    application:set_env(aecore, Key, Value),
    try Fun()
    after application:unset_env(aecore, Key)
    end.

frag(N, M, Payload) ->
    <<0:16, N:16, M:16, Payload/binary>>.

max_fragments(Size) ->
    (Size + ?FRAGMENT_PAYLOAD - 1) div ?FRAGMENT_PAYLOAD.

msg(Type, Data) ->
    <<(aec_peer_messages:tag(Type)):16, (aec_peer_messages:serialize(Type, Data))/binary>>.

response(Type, Obj) ->
    <<(aec_peer_messages:tag(response)):16,
      (aec_peer_messages:serialize_response(Type, 1, {ok, Obj}))/binary>>.

hashes(N) ->
    [<<I:256>> || I <- lists:seq(1, N)].

key_unfolds(N) ->
    [aeser_rlp:encode(aeserialization:encode_fields([{type, int}, {key, binary}],
                                                    [{type, 3}, {key, <<I:256>>}]))
     || I <- lists:seq(1, N)].

node_unfolds(N) ->
    [aeser_rlp:encode(aeserialization:encode_fields([{type, int}, {path, binary}, {node, binary}],
                                                    [{type, 0}, {path, <<1:4, (I rem 4096):12>>},
                                                     {node, <<I:256>>}]))
     || I <- lists:seq(1, N)].

random_spend(Nonce, PayloadSize) ->
    #{ public := PK, secret := SK } = enacl:sign_keypair(),
    signed_spend(PK, SK, Nonce, PayloadSize).

signed_spend(PK, SK, Nonce, PayloadSize) ->
    Id = aeser_id:create(account, PK),
    {ok, Tx} = aec_spend_tx:new(#{ sender_id => Id, recipient_id => Id, amount => 1,
                                   fee => 100000000000000000, ttl => 0, nonce => Nonce,
                                   payload => crypto:strong_rand_bytes(PayloadSize) }),
    aec_test_utils:sign_tx(Tx, SK).

%% A key block followed by NMicro micro blocks of about Size bytes each.
generation(NMicro, Size) ->
    Protocol = aec_hard_forks:protocol_effective_at_height(1),
    KB = aec_blocks:new_key(1, <<1:256>>, <<1:256>>, <<2:256>>, 16#2100ffff, 0, 1000,
                            default, Protocol, <<3:256>>, <<4:256>>),
    {ok, KHash} = aec_blocks:hash_internal_representation(KB),
    MBs = [aec_blocks:new_micro(1, KHash, KHash, <<2:256>>, <<5:256>>, [random_spend(I, Size)],
                                1000 + I, no_fraud, Protocol)
           || I <- lists:seq(1, NMicro)],
    {KB, MBs}.

make_spend_tx(Sender) ->
    #{ public := OtherPubkey } = enacl:sign_keypair(),
    SenderId = aeser_id:create(account, Sender),
    Recipient = aeser_id:create(account, OtherPubkey),
    aec_spend_tx:new(#{ sender_id    => SenderId
                       , recipient_id => Recipient
                       , amount       => 4
                       , fee          => 1
                       , ttl          => 100
                       , nonce        => 1
                       , payload      => <<>>
                       }).
