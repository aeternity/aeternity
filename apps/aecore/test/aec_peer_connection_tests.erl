%%%-------------------------------------------------------------------
%%% @copyright (C) 2026, Aeternity Anstalt
%%%-------------------------------------------------------------------

-module(aec_peer_connection_tests).

-include_lib("eunit/include/eunit.hrl").

-define(TEST_MODULE, aec_peer_connection).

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
%% the receive path in handle_info({noise, _, <<Type:16, Payload/binary>>}, _)
%% expects. If this regresses to the inner tx only, gossiped txs stop parsing.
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

%% Largest fragment payload: Noise packet - length prefix - fragment header - MAC.
-define(FRAGMENT_PAYLOAD, (16#FFFF - 2 - 6 - 16)).

fragment_reassembly_test_() ->
    [{"Fragments of a message are reassembled in order",
      fun() ->
              with_peers_mock(
                fun() ->
                        {noreply, S1} = frag(state(initiator), 1, 3, <<"a">>),
                        {noreply, S2} = frag(S1, 2, 3, <<"b">>),
                        {noreply, S3} = frag(S2, 3, 3, <<"c">>),
                        ?assertEqual(false, maps:is_key(fragments, S3)),
                        ?assertEqual(<<"abc">>, receive {noise, unused, Msg} -> Msg
                                                after 0 -> none end)
                end)
      end},
     {"A fragment count above the regular size limit is rejected",
      fun() ->
              with_peers_mock(
                fun() ->
                        Max = max_fragments(1048576),
                        ?assertMatch({noreply, _}, frag(state(initiator), 1, Max, <<>>)),
                        ?assertMatch({stop, normal, _}, frag(state(initiator), 1, Max + 1, <<>>)),
                        ?assertMatch({stop, normal, _}, frag(state(initiator), 1, 65535, <<>>))
                end)
      end},
     {"The configured regular size limit bounds the fragment count",
      fun() ->
              with_peers_mock(
                fun() ->
                        application:set_env(aecore, sync_max_regular_message_size, 131072),
                        try
                            Max = max_fragments(131072),
                            ?assertMatch({noreply, _}, frag(state(initiator), 1, Max, <<>>)),
                            ?assertMatch({stop, normal, _}, frag(state(initiator), 1, Max + 1, <<>>))
                        after
                            application:unset_env(aecore, sync_max_regular_message_size)
                        end
                end)
      end},
     {"A requested generation or tx pool response may be fragmented up to the bulk limit",
      fun() ->
              with_peers_mock(
                fun() ->
                        Max = max_fragments(67108864),
                        Gen = response_head(generation, true),
                        ?assertMatch({noreply, _}, frag(requesting(get_generation), 1, Max, Gen)),
                        ?assertMatch({stop, normal, _}, frag(requesting(get_generation), 1, Max + 1, Gen)),
                        Txs = response_head(txs, true),
                        ?assertMatch({noreply, _}, frag(requesting(tx_pool), 1, Max, Txs)),
                        ?assertMatch({stop, normal, _}, frag(requesting(tx_pool), 1, Max + 1, Txs))
                end)
      end},
     {"A tx pool response is bulk only for the sync_get phase",
      fun() ->
              with_peers_mock(
                fun() ->
                        Max = max_fragments(1048576),
                        Txs = response_head(txs, true),
                        lists:foreach(
                          fun(Phase) ->
                                  S = (requesting(tx_pool))#{ tx_pool => Phase },
                                  ?assertMatch({stop, normal, _}, frag(S, 1, Max + 1, Txs))
                          end,
                          [txps_init, txps_unfold, txps_finish])
                end)
      end},
     {"The configured bulk limit bounds the fragment count",
      fun() ->
              with_peers_mock(
                fun() ->
                        application:set_env(aecore, sync_max_message_size, 2097152),
                        try
                            Max = max_fragments(2097152),
                            Gen = response_head(generation, true),
                            ?assertMatch({noreply, _}, frag(requesting(get_generation), 1, Max, Gen)),
                            ?assertMatch({stop, normal, _}, frag(requesting(get_generation), 1, Max + 1, Gen))
                        after
                            application:unset_env(aecore, sync_max_message_size)
                        end
                end)
      end},
     {"A bulk response without a matching request gets the regular limit",
      fun() ->
              with_peers_mock(
                fun() ->
                        Max = max_fragments(1048576),
                        Gen = response_head(generation, true),
                        ?assertMatch({noreply, _}, frag(state(initiator), 1, Max, Gen)),
                        ?assertMatch({stop, normal, _}, frag(state(initiator), 1, Max + 1, Gen)),
                        ?assertMatch({stop, normal, _}, frag(requesting(tx_pool), 1, Max + 1, Gen)),
                        ?assertMatch({stop, normal, _}, frag(requesting(get_generation), 1, Max + 1,
                                                              response_head(txs, true)))
                end)
      end},
     {"Other responses and unwrapped messages get the regular limit",
      fun() ->
              with_peers_mock(
                fun() ->
                        Max = max_fragments(1048576),
                        Requesting = requesting(get_generation),
                        ?assertMatch({stop, normal, _},
                                     frag(Requesting, 1, Max + 1, response_head(header_hashes, true))),
                        ?assertMatch({stop, normal, _},
                                     frag(Requesting, 1, Max + 1, response_head(generation, false))),
                        ?assertMatch({stop, normal, _},
                                     frag(Requesting, 1, Max + 1,
                                          <<(aec_peer_messages:tag(generation)):16, 0:512>>)),
                        ?assertMatch({stop, normal, _},
                                     frag(Requesting, 1, Max + 1,
                                          <<(aec_peer_messages:tag(micro_block)):16, 0:512>>)),
                        ?assertMatch({noreply, _},
                                     frag(Requesting, 1, Max,
                                          <<(aec_peer_messages:tag(micro_block)):16, 0:512>>))
                end)
      end},
     {"A truncated or malformed response head gets the regular limit",
      fun() ->
              with_peers_mock(
                fun() ->
                        Max = max_fragments(1048576),
                        Requesting = requesting(get_generation),
                        Tag = aec_peer_messages:tag(response),
                        lists:foreach(
                          fun(Head) ->
                                  ?assertMatch({stop, normal, _},
                                               frag(Requesting, 1, Max + 1, <<Tag:16, Head/binary>>))
                          end,
                          [<<>>, <<16#f9>>, <<16#f9, 16#10, 16#00>>, <<16#f9, 16#10, 16#00, 1, 1>>,
                           <<16#c0>>, <<16#b8, 1, 2>>, <<16#f9, 16#10, 16#00, 1, 1, 16#81>>])
                end)
      end},
     {"An error response is never bulk",
      fun() ->
              with_peers_mock(
                fun() ->
                        Max = max_fragments(1048576),
                        Tag = aec_peer_messages:tag(response),
                        Err = aec_peer_messages:serialize_response(generation, 1, {error, <<"reason">>}),
                        ?assertMatch({stop, normal, _},
                                     frag(requesting(get_generation), 1, Max + 1, <<Tag:16, Err/binary>>))
                end)
      end},
     {"The announced fragment count cannot change",
      fun() ->
              with_peers_mock(
                fun() ->
                        {noreply, S1} = frag(state(initiator), 1, 3, <<>>),
                        ?assertMatch({stop, normal, _}, frag(S1, 2, 4, <<>>))
                end)
      end},
     {"Fragments out of order are rejected",
      fun() ->
              with_peers_mock(
                fun() ->
                        {noreply, S1} = frag(state(initiator), 1, 4, <<>>),
                        ?assertMatch({stop, normal, _}, frag(S1, 3, 4, <<>>))
                end)
      end},
     {"The last fragment cannot complete a message with missing fragments",
      fun() ->
              with_peers_mock(
                fun() ->
                        {noreply, S1} = frag(state(initiator), 1, 3, <<>>),
                        ?assertMatch({stop, normal, _}, frag(S1, 3, 3, <<>>)),
                        ?assertEqual(none, receive {noise, unused, M} -> M after 0 -> none end)
                end)
      end},
     {"A message announced as a single fragment is rejected",
      fun() ->
              with_peers_mock(
                fun() ->
                        ?assertMatch({stop, normal, _}, frag(state(initiator), 1, 1, <<>>))
                end)
      end},
     {"A new first fragment replaces an unfinished message",
      fun() ->
              with_peers_mock(
                fun() ->
                        {noreply, S1} = frag(state(initiator), 1, 3, <<"a">>),
                        {noreply, S2} = frag(S1, 1, 5, <<"b">>),
                        ?assertMatch(#{fragments := {5, 1, _, [<<"b">>]}}, S2)
                end)
      end},
     {"A responder rejects fragments until its first ping is handled",
      fun() ->
              with_peers_mock(
                fun() ->
                        Responder = state(responder),
                        ?assertMatch({stop, normal, _}, frag(Responder, 1, 3, <<>>)),
                        ?assertMatch({noreply, _}, frag(Responder#{ port => 3015 }, 1, 3, <<>>))
                end)
      end},
     {"An unfinished message is dropped when its timeout expires",
      fun() ->
              with_peers_mock(
                fun() ->
                        {noreply, S1} = frag(state(initiator), 1, 3, <<>>),
                        #{ fragments := {_, _, Ref, _} } = S1,
                        ?assertMatch({stop, normal, _},
                                     ?TEST_MODULE:handle_info({timeout, Ref, fragment_timeout}, S1)),
                        ?assertEqual({noreply, S1},
                                     ?TEST_MODULE:handle_info({timeout, make_ref(), fragment_timeout}, S1))
                end)
      end}
    ].

state(Role) ->
    #{ role => Role, r_pubkey => <<1:256>>, status => error }.

%% A connection with an outstanding request of the given kind (a tx pool
%% request is a sync_get unless the test says otherwise).
requesting(tx_pool) ->
    (requesting_kind(tx_pool))#{ tx_pool => txps_get };
requesting(Kind) ->
    requesting_kind(Kind).

requesting_kind(Kind) ->
    (state(initiator))#{ requests => #{ Kind => {Kind, {self(), make_ref()}, make_ref()} } }.

max_fragments(MaxMessageSize) ->
    (MaxMessageSize + ?FRAGMENT_PAYLOAD - 1) div ?FRAGMENT_PAYLOAD.

%% What the first fragment of a response with a long object looks like.
response_head(Type, Result) ->
    Template = [{vsn, int}, {result, bool}, {type, int}, {reason, binary}, {object, binary}],
    Flds = aeserialization:encode_fields(
             Template,
             [{vsn, 1}, {result, Result}, {type, aec_peer_messages:tag(Type)},
              {reason, <<>>}, {object, crypto:strong_rand_bytes(70000)}]),
    Rlp = aeser_rlp:encode(Flds),
    <<(aec_peer_messages:tag(response)):16, (binary:part(Rlp, 0, 64))/binary>>.

frag(State, N, M, Payload) ->
    ?TEST_MODULE:handle_fragment(State, N, M, Payload).

with_peers_mock(Fun) ->
    meck:new(aec_peers, [passthrough]),
    meck:expect(aec_peers, connection_failed, fun(_, _) -> ok end),
    try
        Fun()
    after
        meck:unload(aec_peers)
    end.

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
