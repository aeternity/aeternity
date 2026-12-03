-module(aec_db_tests).

-include_lib("eunit/include/eunit.hrl").
-include("blocks.hrl").

-define(compareBlockResults(B1, B2),
        ?assertEqual(aec_blocks:serialize_to_binary(B1),
                     aec_blocks:serialize_to_binary(B2))).

-define(compareLists(L1, L2),
        ?assertEqual(lists:sort(L1),lists:sort(L2))).

block_hash(B) ->
    {ok, Hash} = aec_headers:hash_header(aec_blocks:to_header(B)),
    Hash.

kill_and_restart_conductor() ->
    %% Stop server
    ok = aec_conductor:stop(),
    %% check that it is dead.
    dead =
        try sys:get_status(aec_conductor)
        catch exit:{noproc, _} -> dead
        end,
    %% Restart server
    {ok, _} = aec_conductor:start_link([{autostart, false}]),
    server_up = wait_for_conductor(),
    ok.

wait_for_conductor() ->
    try sys:get_status(aec_conductor),
        server_up
    catch exit:{noproc, _} ->
        timer:sleep(10),
        wait_for_conductor()
    end.

write_chain_test_() ->
    {foreach,
     fun() ->
             ok = application:ensure_started(gproc),
             aec_test_utils:start_chain_db(),
             meck:new(aec_mining, [passthrough]),
             meck:expect(aec_mining, verify, fun(_, _, _, _) -> true end),
             meck:new(aec_events, [passthrough]),
             meck:expect(aec_events, publish, fun(_, _) -> ok end),
             aec_test_utils:mock_genesis_and_forks(),
             TmpDir = aec_test_utils:aec_keys_setup(),
             {ok, PubKey} = aec_keys:get_pubkey(),
             ok = application:set_env(aecore, beneficiary, aeser_api_encoder:encode(account_pubkey, PubKey)),
             {ok, _} = aec_tx_pool:start_link(),
             {ok, _} = aec_conductor:start_link([{autostart, false}]),
             TmpDir
     end,
     fun(TmpDir) ->
             ok = aec_conductor:stop(),
             ok = aec_tx_pool:stop(),
             ok = application:unset_env(aecore, beneficiary),
             aec_test_utils:aec_keys_cleanup(TmpDir),
             aec_test_utils:unmock_genesis_and_forks(),
             meck:unload(aec_events),
             meck:unload(aec_mining),
             aec_test_utils:stop_chain_db(),
             ok = application:stop(gproc)
     end,
     [{"Write a block to chain and read it back.",
       fun() ->
               GB = aec_test_utils:genesis_block(),
               ok = aec_conductor:post_block(GB),

               Hash = block_hash(GB),

               Block = aec_db:get_block(Hash),

               %% Check block apart from state trees.
               ?compareBlockResults(GB, Block),

               %% Genesis should be top block
               TopBlockHash = aec_db:get_top_block_hash(),
               ?assertEqual(Hash, TopBlockHash),

               ok
       end},
      {"Build chain with genesis block plus 2 blocks",
       fun() ->
               [GB, B1, B2] = aec_test_utils:gen_blocks_only_chain(3),

               GHash = block_hash(GB),
               Block = aec_db:get_block(GHash),

               %% Check block apart from state trees.
               ?compareBlockResults(GB, Block),

               %% Genesis should be top block
               TopBlockHash = aec_db:get_top_block_hash(),
               ?assertEqual(GHash, TopBlockHash),

               %% Add one block
               ?assertEqual(ok, aec_conductor:post_block(B1)),

               %% B1 should be the top block
               NewTopBlockHash = aec_db:get_top_block_hash(),
               ?assertEqual(block_hash(B1), NewTopBlockHash),

               %% Add another block
               ?assertEqual(ok, aec_conductor:post_block(B2)),

               %% Now B2 should be the top block
               LastTopBlockHash = aec_db:get_top_block_hash(),
               ?assertEqual(block_hash(B2), LastTopBlockHash),

               ok
       end},
      {"Throughput test building chain with 100 blocks in ram",
       fun() ->
               %% Setup
               TotalBlockCount = 100,
               TestFun = fun(B) -> ok = aec_db:write_block(B) end,
               [_GB | Blocks] = aec_test_utils:gen_blocks_only_chain(TotalBlockCount + 1),
               Opts = #{db_mode => ram, test_fun => {aec_db, write_block},
                        block_type => key},
               aec_test_utils:run_throughput_test(TestFun, Blocks, Opts),

               ok
       end}
     ]}.

restart_test_() ->
    {foreach,
     fun() ->
             ok = application:ensure_started(gproc),
             TmpDir = aec_test_utils:aec_keys_setup(),
             {ok, PubKey} = aec_keys:get_pubkey(),
             ok = application:set_env(aecore, beneficiary, aeser_api_encoder:encode(account_pubkey, PubKey)),
             aec_test_utils:start_chain_db(),
             meck:new(aec_events, [passthrough]),
             meck:expect(aec_events, publish, fun(_, _) -> ok end),
             meck:new(aec_mining, [passthrough]),
             meck:expect(aec_mining, verify, fun(_, _, _, _) -> true end),
             aec_test_utils:mock_genesis_and_forks(),
             {ok, _} = aec_tx_pool:start_link(),
             {ok, _} = aec_conductor:start_link([{autostart, false}]),
             TmpDir
     end,
     fun(TmpDir) ->
             ok = aec_tx_pool:stop(),
             aec_test_utils:unmock_genesis_and_forks(),
             meck:unload(aec_mining),
             meck:unload(aec_events),
             aec_test_utils:stop_chain_db(),
             ok = application:unset_env(aecore, beneficiary),
             aec_test_utils:aec_keys_cleanup(TmpDir),
             ok = application:stop(gproc)
     end,
     [{"Build chain, then kill server, check that chain is read back.",
       fun() ->
               [GB, B1, B2] = aec_test_utils:gen_blocks_only_chain(3),
               ?assertEqual({ok, GB}, aec_chain:get_key_block_by_height(0)),
               ?assertEqual(ok, aec_conductor:post_block(B1)),
               ?assertEqual(ok, aec_conductor:post_block(B2)),
               %% Now B2 should be the top block
               TopBlockHash = aec_db:get_top_block_hash(),
               B2Hash = block_hash(B2),
               ?assertEqual(B2Hash, TopBlockHash),
               ChainTop1 = aec_chain:top_block(),
               ?compareBlockResults(B2, ChainTop1),

               %% Check the state trees from persistence
               {ok, ChainTop1Hash} =
                   aec_blocks:hash_internal_representation(ChainTop1),
               {ok, ChainTop1State} =
                   aec_chain:get_block_state(ChainTop1Hash),
               ?assertEqual(ChainTop1State,
                            aec_db:get_block_state(TopBlockHash)),

               %% Kill chain server

               kill_and_restart_conductor(),
               NewTopBlockHash = aec_db:get_top_block_hash(),
               ?assertEqual(B2Hash, NewTopBlockHash),

               ChainTop2 = aec_chain:top_block(),
               ?compareBlockResults(B2, ChainTop2),

               %% Compare the trees after restart
               %% Check the state trees from persistence
               {ok, ChainTop2Hash} =
                   aec_blocks:hash_internal_representation(ChainTop2),
               {ok, ChainTop2State} =
                   aec_chain:get_block_state(ChainTop2Hash),
               ?assertEqual(ChainTop1State,
                            ChainTop2State),

               ok
       end}
     ]}.

persisted_valid_gen_block_test_() ->
    {foreach,
     fun() ->
             TmpDir = aec_test_utils:aec_keys_setup(),
             aec_test_utils:mock_genesis_and_forks(),
             meck:new(aec_db, [passthrough]),
             TmpDir
     end,
     fun(TmpDir) ->
             meck:unload(aec_db),
             aec_test_utils:aec_keys_cleanup(TmpDir),
             aec_test_utils:unmock_genesis_and_forks(),
             application:set_env(aecore, persist, false)
     end,
     [{"Check persisted validation of genesis block, persistence OFF",
       fun() ->
            application:set_env(aecore, persist, false),
            ?assertEqual(true, aec_db:persisted_valid_genesis_block())
       end},
      {"Check persisted validation of genesis block, persistence ON",
       fun() ->
            application:set_env(aecore, persist, true),

            meck:expect(aec_db, get_genesis_hash, 0, undefined),
            ?assertEqual(true, aec_db:persisted_valid_genesis_block()),

            {ok, ExpectedGH} = aec_headers:hash_header(aec_block_genesis:genesis_header()),

            meck:expect(aec_db, get_genesis_hash, 0, ExpectedGH),
            ?assertEqual(true, aec_db:persisted_valid_genesis_block()),

            meck:expect(aec_db, get_genesis_hash, 0, <<"invalid genesis block hash">>),
            ?assertEqual(false, aec_db:persisted_valid_genesis_block()),
            ok
       end}
     ]}.

persisted_database_write_error_test_() ->
    {foreach,
     fun() ->
             Persist = application:get_env(aecore, persist),
             application:set_env(aecore, persist, true),
             aec_db:check_db(),
             aec_db:clear_db(),
             TmpDir = aec_test_utils:aec_keys_setup(),
             aec_test_utils:mock_genesis_and_forks(),
             {TmpDir, Persist}
     end,
     fun({TmpDir, Persist}) ->
             aec_test_utils:unmock_genesis_and_forks(),
             aec_test_utils:aec_keys_cleanup(TmpDir),
             application:stop(mnesia),
             application:set_env(aecore, persist, Persist),
             ok = mnesia:delete_schema([node()])
     end,
     [
      {"Throughput test building chain with 10 blocks on disc",
       fun() ->
               %% Setup
               TotalBlockCount = 10,
               TestFun = fun(B) -> ok = aec_db:write_block(B) end,
               [_GB | Blocks] = aec_test_utils:gen_blocks_only_chain(TotalBlockCount + 1),
               Opts = #{db_mode => disc, test_fun => {aec_db, write_block},
                        block_type => key},
               aec_test_utils:run_throughput_test(TestFun, Blocks, Opts),

               ok
       end}
     ]}.

peers_test_() ->
    {foreach,
     fun() ->
          Persist = application:get_env(aecore, persist),
          application:set_env(aecore, persist, true),
          aec_db:check_db(),
          aec_db:clear_db(),
          Persist

     end,
     fun(Persist) ->
          application:stop(mnesia),
          application:set_env(aecore, persist, Persist),
          ok = mnesia:delete_schema([node()])
     end,
     [{"Write and retrieve a peer",
       fun() ->
           P1 = untrusted_peer(),
           aec_db:write_peer(P1),
           [P1] = aec_db:read_all_peers(),
           ok
       end},
      {"Write and retrieve a trusted peer",
       fun() ->
           P1 = trusted_peer(),
           aec_db:write_peer(P1),
           [P1] = aec_db:read_all_peers(),
           ok
       end},
      {"Write and delete a peer",
       fun() ->
           P1 = untrusted_peer(),
           aec_db:write_peer(P1),
           [P1] = aec_db:read_all_peers(),
           aec_db:delete_peer(P1),
           [] = aec_db:read_all_peers(),
           ok
       end},
      {"Update peer",
       fun() ->
           P1U = untrusted_peer(),
           aec_db:write_peer(P1U),
           [P1U] = aec_db:read_all_peers(),
           P1T = aec_peer:set_trusted(P1U, true),
           aec_db:write_peer(P1T),
           [P1T] = aec_db:read_all_peers(),
           aec_db:delete_peer(P1T),
           [] = aec_db:read_all_peers(),
           P2 = untrusted_peer(),
           aec_db:write_peer(P2),
           [P2] = aec_db:read_all_peers(),
           P2Updated =
              aec_peer:set_source(P2, aec_peers_pool_tests:random_address()),
           aec_db:write_peer(P2Updated),
           [P2Updated] = aec_db:read_all_peers(),
           aec_db:delete_peer(P2Updated),
           [] = aec_db:read_all_peers(),
           ok
       end},
      {"Write a couple of peers",
       fun() ->
           P1 = untrusted_peer(),
           aec_db:write_peer(P1),
           P2 = untrusted_peer(),
           aec_db:write_peer(P2),
           P3 = untrusted_peer(),
           aec_db:write_peer(P3),
           ?compareLists(aec_db:read_all_peers(), [P1, P2, P3]),
           P4 = untrusted_peer(),
           aec_db:write_peer(P4),
           ?compareLists(aec_db:read_all_peers(), [P1, P2, P3, P4]),
           aec_db:delete_peer(P1),
           ?compareLists(aec_db:read_all_peers(), [P2, P3, P4]),
           ok
       end}
     ]}.

%% load_database/0 turns the direct mrdb API on. eunit runs every module in one VM, so its
%% aec_db persistent terms are put back, by setup itself if it fails (eunit skips cleanup then).
direct_api_reads_test_() ->
    {foreach,
     fun start_direct_api_db/0,
     fun stop_direct_api_db/1,
     [{"Single-row chain reads outside a DB activity open no activity and write nothing",
       fun single_row_reads_open_no_activity/0}] ++
     [{Title ++ " (" ++ atom_to_list(Mode) ++ " tree context)", fun() -> Test(Mode) end}
      || Mode <- [transaction, dirty],
         {Title, Test} <- [{"Tree node reads outside a DB activity open no activity and "
                            "write only promotions",
                            fun tree_node_reads_open_no_activity/1},
                           {"Reads inside a transaction see its uncommitted writes",
                            fun reads_see_uncommitted_writes/1}]]}.

start_direct_api_db() ->
    PTs = aec_db_pts(),
    try
        aec_test_utils:start_chain_db(disc),
        ok = aec_db:load_database(),
        meck:new(mrdb, [passthrough]),
        PTs
    catch Class:Reason:Stack ->
        catch stop_direct_api_db(PTs),
        erlang:raise(Class, Reason, Stack)
    end.

stop_direct_api_db(PTs) ->
    catch meck:unload(mrdb),
    restore_aec_db_pts(PTs),
    aec_test_utils:stop_chain_db().

single_row_reads_open_no_activity() ->
    assert_direct_api(),
    Hash = crypto:strong_rand_bytes(32),
    W = wal_writes(),
    ok = aec_db:write_genesis_hash(Hash),
    ?assertEqual(W + 1, wal_writes()),
    NoRow = {error, {badmatch, []}},
    Reads = [{get_genesis_hash, [], Hash},
             {has_block, [Hash], false},
             {is_in_tx_pool, [Hash], false},
             {get_header, [Hash], NoRow},
             {get_block_state, [Hash], NoRow},
             {get_signed_tx, [Hash], NoRow},
             {chain_migration_status, [no_such_migration], done},
             {read_last_gc_switch, [], 0},
             {read_last_gc_scan, [], error}]
        ++ [{F, [Hash], none} || F <- [find_block_tx_hashes, find_header, find_key_block,
                                      find_discovered_pof, find_block_state,
                                      find_block_difficulty, find_block_fees,
                                      find_block_fork_id, find_block_fraud_status,
                                      find_block_state_and_data, find_signed_tx,
                                      find_signal_count]],
    ?assertEqual([], [{F, Res, Cost} || {F, Args, Expected} <- Reads,
                                        {Res, Cost} <- [apply_counting(aec_db, F, Args)],
                                        {Res, Cost} =/= {Expected, {0, 0}}]),
    %% Its only DB read is the top block node
    ?assertEqual({error, {0, 0}},
                 apply_counting(aec_chain_state, get_key_block_hash_at_height, [0])).

tree_node_reads_open_no_activity(Mode) ->
    assert_direct_api(),
    Ctxt = aec_db:new_tree_context(Mode, accounts),
    {H1, V1} = tree_node(),
    ok = aec_db:enter_tree_node(H1, V1, Ctxt),
    {H2, V2} = secondary_only_node(Ctxt),
    {H3, V3} = secondary_only_node(Ctxt),
    Promoted = #{result => {value, V3}, source => aec_db:primary_state_tab(accounts),
                 promoted => true},
    %% {F, Args, Result, WAL writes}: only a promotion writes, one row
    Reads = [{lookup_tree_node, [H1, Ctxt], {value, V1}, 0},
             {lookup_tree_node, [H2, Ctxt], {value, V2}, 1},
             {lookup_tree_node, [H3, Ctxt, #{}], Promoted, 1},
             {node_is_in_primary, [H2, Ctxt], true, 0},
             {node_is_in_primary, [H3, Ctxt], true, 0},
             {lookup_tree_node, [<<0:256>>, Ctxt], none, 0}],
    ?assertEqual([], [{F, Args, Res, Cost} || {F, Args, Expected, Wal} <- Reads,
                                              {Res, Cost} <- [apply_counting(aec_db, F, Args)],
                                              {Res, Cost} =/= {Expected, {0, Wal}}]).

%% read_in_context runs reads bare: they must still join the enclosing transaction
reads_see_uncommitted_writes(Mode) ->
    assert_direct_api(),
    Ctxt = aec_db:new_tree_context(Mode, accounts),
    {H, V} = tree_node(),
    Hash = crypto:strong_rand_bytes(32),
    ?assertEqual({{value, V}, Hash},
                 aec_db:ensure_transaction(
                   fun() ->
                           ok = aec_db:enter_tree_node(H, V, Ctxt),
                           ok = aec_db:write_genesis_hash(Hash),
                           {aec_db:lookup_tree_node(H, Ctxt), aec_db:get_genesis_hash()}
                   end)).

%% M:F(Args...), or {Class, Reason} if it raises, and the mrdb activities and WAL writes it made
apply_counting(M, F, Args) ->
    meck:reset(mrdb),
    W = wal_writes(),
    Res = try apply(M, F, Args) catch Class:Reason -> {Class, Reason} end,
    {Res, {meck:num_calls(mrdb, activity, '_', self()), wal_writes() - W}}.

%% RocksDB counts every WAL write, an empty commit included
wal_writes() ->
    #{db_ref := Db} = mrdb:get_ref({admin, rocksdb_copies}),
    {ok, Stats} = rocksdb:get_property(Db, <<"rocksdb.dbstats">>),
    {match, [N]} = re:run(Stats, "Cumulative WAL: (\\d+) writes",
                          [{capture, all_but_first, binary}]),
    binary_to_integer(N).

secondary_only_node(Ctxt) ->
    {H, V} = tree_node(),
    ok = aec_db:write(aec_db:secondary_state_tab(accounts), {aec_account_state, H, V}, write),
    ?assertNot(aec_db:node_is_in_primary(H, Ctxt)),
    {H, V}.

%% On the mnesia API these tests would pass without exercising anything
assert_direct_api() ->
    ?assert(persistent_term:get({aec_db, direct_api}, false)).

%% A real node hash, so lookups also pass with db_safe_access on
tree_node() ->
    V = crypto:strong_rand_bytes(64),
    {aec_hash:hash(header, aeser_rlp:encode(V)), V}.

aec_db_pts() ->
    [KV || {K, _} = KV <- persistent_term:get(), is_aec_db_key(K)].

is_aec_db_key(K) ->
    is_tuple(K) andalso tuple_size(K) > 0 andalso element(1, K) =:= aec_db.

restore_aec_db_pts(PTs) ->
    [persistent_term:erase(K) || {K, _} <- aec_db_pts(),
                                 not lists:keymember(K, 1, PTs)],
    [persistent_term:put(K, V) || {K, V} <- PTs],
    ok.

untrusted_peer() ->
    aec_peers_pool_tests:random_peer(#{trusted => false}).

trusted_peer() ->
    aec_peers_pool_tests:random_peer(#{trusted => true}).

