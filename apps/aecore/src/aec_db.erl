%%% -*- erlang-indent-level:4; indent-tabs-mode: nil -*-
%%%-------------------------------------------------------------------
%%% @copyright (C) 2017, Aeternity Anstalt
%%% @doc
%%% API to the Aeternity node db
%%% @end
%%%-------------------------------------------------------------------
-module(aec_db).

-export([check_db/0,                    % called from setup hook
         start_db/0,                    %  ------ " ------
         initialize_db/1,               % assumes mnesia started
         load_database/0,               % called in aecore app start phase
         tables/1,                      % for e.g. test database setup
         clear_db/0,                    % mostly for test purposes
         tab_copies/1,                  % for create_tables hooks
         check_table/3,                 % for check_tables hooks
         tab/4,
         persisted_valid_genesis_block/0
        ]).

-export([ensure_transaction/1,
         ensure_dirty/1,
         ensure_activity/2,
         activity/2]).

%% Mimicking the aec_persistence API used by aec_conductor_chain
-export([has_block/1,
         write_block/1,
         write_block/2,
         write_block_state/6,
         update_trees_and_block_state/2,
         write_discovered_pof/2,
         write_genesis_hash/1,
         write_top_block_node/2,
         write_finalized_height/1,
         write_signal_count/2,
         find_block/1,
         find_block_tx_hashes/1,
         find_discovered_pof/1,
         find_header/1,
         dirty_find_header/1,
         find_headers_at_height/1,
         find_key_headers_and_hash_at_height/1,
         find_headers_and_hash_at_height/1,
         find_key_block/1,
         find_signed_tx/1,
         find_signal_count/1,
         get_block/1,
         get_header/1,
         get_genesis_hash/0,
         get_signed_tx/1,
         dirty_get_signed_tx/1,
         get_top_block_hash/0,
         get_top_block_node/0,
         dirty_get_top_block_node/0,
         get_finalized_height/0,
         dirty_get_finalized_height/0,
         get_block_state/1,
         get_block_state/2,
         get_block_state_partial/3,
         get_block_from_micro_header/2
        ]).

%% Location of chain transactions
-export([ add_tx_location/2
        , add_tx/1
        , remove_tx/1
        , add_tx_hash_to_mempool/1
        , is_in_tx_pool/1
        , find_tx_location/1
        , find_tx_with_location/1
        , remove_tx_from_mempool/1
        , remove_tx_location/1
        , gc_tx/1
        ]).

%% Only to be used from aec_tx_pool:init/1
-export([ fold_mempool/2
        ]).

%% GC-related
-export([ gced_tables/0
        , primary_state_tab/1
        , make_primary_state_tab/2
        , secondary_state_tab/1
        , write_last_gc_switch/1
        , read_last_gc_switch/0
        , read_last_gc_switch/1
        , write_last_gc_scan/1
        , read_last_gc_scan/0 ]).

%% MP trees backend
-export([ tree_table_name/1
        , new_tree_context/2
        , lookup_tree_node/2
        , lookup_tree_node/3
        , enter_tree_node/3
        , node_is_in_primary/2
        ]).

-export([ find_block_state/1
        , find_block_state/2
        , find_block_state_partial/3
        , find_block_difficulty/1
        , find_block_fees/1
        , find_block_fork_id/1
        , find_block_fraud_status/1
        , find_block_state_and_data/1
        , find_block_state_and_data/2
        ]).

-export([ write_peer/1
        , delete_peer/1
        , read_all_peers/0
        ]).

%% Fork tracking and selection
-export([ find_chain_end_hashes/0
        , mark_chain_end_hash/1
        , unmark_chain_end_hash/1
        , start_chain_migration/1
        , finish_chain_migration/1
        , chain_migration_status/1
        ]).

%% Migrate standalone rocksdb instances to column families
-export([ migrate_tables/0
        , migrate_tables/1
        , migrate_tables/2
        ]).

%% Mnesia access wrappers
-export([ read/2
        , dirty_read/2
        , index_read/3
        , write/1
        , write/3
        , delete/2
        , delete/3
        , select/1
        , select/2
        , select/4
        , dirty_select/2
        , foldl/3
        , dirty_first/1
        , clear_table/1 ]).

-export([cleanup/0]).

-export([backend_mode/0]).

-ifdef(TEST).
-export([ install_test_env/0
        , uninstall_test_env/0 ]).
-endif.

-include("blocks.hrl").
-include("aec_db.hrl").

-define(IF_RDB(TrueExpr, FalseExpr), case use_mrdb_api() of
                                         true ->
                                             TrueExpr;
                                         false ->
                                             FalseExpr
                                     end).

%% - transactions
%% - headers
%% - block  [transaction_ids]
%% - oracle_state
%% - oracle_cache
%% - account_state
%% - channel_state
%% - name_service_state
%% - name_service_cache
%% - one per state tree
%% - untrusted peers

%% Persistent-term keys.
%% For cleanup purposes, we ensure that element(1,Key) == ?MODULE
-define(PT_BYPASS,                  {?MODULE, mnesia_bypass}).
-define(PT_DIRECT_API,              {?MODULE, direct_api}).
-define(PT_ADDED_PTS,               {?MODULE, added_pts}).
-define(PT_BACKEND_MODULE,          {?MODULE, backend_module}).
-define(PT_CHAIN_MIGRATION(Key),    {?MODULE, chain_migration, Key}).
-define(PT_MIGRATION_KEY_HEADERS,   {?MODULE, chain_migration, key_headers}).
-define(PT_PRIMARY_STATE_TAB(Tree), {?MODULE, primary_state_tab, Tree}).


-define(TAB(Record),
        {Record, tab(Mode, Record, record_info(fields, Record), [])}).
-define(TAB(Record, Extra),
        {Record, tab(Mode, Record, record_info(fields, Record), Extra)}).

%% start a transaction if there isn't already one
-define(t(Expr), ensure_transaction(fun() -> Expr end)).

-define(TX_IN_MEMPOOL, []).
-define(PERSIST, true).

%% As table names are to some extent dynamic, it's cumbersome to
%% define a very specific type.
-type table_name() :: atom().

%% With tree names, we do have a specific type.
%% This should be enough for Dialyzer to determine if we're mixing
%% tree names and table names.
-type tree_name() :: aec_trees:tree_name().

-record(tree, { table              :: atom()
              , mode = transaction :: dirty | transaction
            }).

-record(tree_gc, { primary            :: atom()
                 , secondary          :: atom()
                 , record             :: atom()
                 , mode = transaction :: atom()
                }).
-type tree_context() :: #tree{} | #tree_gc{}.
-type value() :: aeu_mp_trees:value().
-type hash() :: aeu_mp_trees:key().

-type gc_table_spec() :: #{ tree := tree_name()
                          , copies := [table_name()] }.
-type map_of_gced_tables() :: #{ table_name() := gc_table_spec() }.

cleanup() ->
    PTs = persistent_term:get(),
    [persistent_term:erase(K) || {K,_} <- PTs,
                                 element(1, K) == ?MODULE],
    ok.

tables(Mode0) ->
    Mode = expand_mode(Mode0),
    Ts = tables_(Mode),
    lager:debug("Tables = ~p", [Ts]),
    Ts.

tables_(Mode) ->
    add_gc_extra_tabs(
      [ ?TAB(aec_blocks)
      , ?TAB(aec_headers, [{index, [height]}])
      , ?TAB(aec_chain_state)
      , ?TAB(aec_contract_state)
      , ?TAB(aec_call_state)
      , ?TAB(aec_block_state)
      , ?TAB(aec_oracle_cache)
      , ?TAB(aec_oracle_state)
      , ?TAB(aec_account_state)
      , ?TAB(aec_channel_state)
      , ?TAB(aec_name_service_cache)
      , ?TAB(aec_name_service_state)
      , ?TAB(aec_signed_tx)
      , ?TAB(aec_tx_location)
      , ?TAB(aec_tx_pool)
      , ?TAB(aec_discovered_pof)
      , ?TAB(aec_signal_count)
      , ?TAB(aec_peers)
      ]).

add_gc_extra_tabs(Tabs) ->
    lists:foldr(fun maybe_add_gc_tab/2, [], Tabs).

maybe_add_gc_tab({Tab, Spec0} = Entry, Acc) ->
    case maps:get(Tab, gced_tables(), undefined) of
        #{copies := Cs} when is_list(Cs) ->
            Tabs = [Tab|Cs],
            Spec = ensure_record_name(Tab, Spec0),
            [{T, note_other_tabs(Tabs -- [T], Spec)} || T <- Tabs] ++ Acc;
        undefined -> [Entry | Acc]
     end.

ensure_record_name(T, Spec) ->
    case lists:keymember(record_name, 1, Spec) of
        true ->
            Spec;
        false ->
            [{record_name, T}|Spec]
    end.

%% Some mapping code for TreeName -> TableName.
%% For users of state trees, we want the API functions (with a few exceptions)
%% to take the tree name (as in aec_trees:tree_name()). This module then needs to
%% keep track of whether GC is enabled, and if so, which physical table is the
%% current primary.
%% The main exception is the make_primary_state_tab/2 function, called by
%% the aec_db_gc module.
%%
%% An unfortunate legacy artifact is that the tree name oracles_cache is fixed
%% in the serialization API, whereas the DB tables name is aec_oracle_cache.
%% outside the aec_db module, it's always oracles_cache.
%%
-spec tree_table_name(binary() | table_name()) -> table_name().
tree_table_name(T) when is_atom(T) ->
    tree_table_name_a(T);
tree_table_name(T) when is_list(T); is_binary(T) ->
    tree_table_name_s(T).

tree_table_name_s(Tree) ->
    S = to_binary(Tree),
    case S of
        <<"accounts">>      -> aec_account_state;
        <<"calls">>         -> aec_call_state;
        <<"channels">>      -> aec_channel_state;
        <<"contracts">>     -> aec_contract_state;
        <<"ns">>            -> aec_name_service_state;
        <<"ns_cache">>      -> aec_name_service_cache;
        <<"oracles">>       -> aec_oracle_state;
        <<"oracles_cache">> -> aec_oracle_cache
    end.

-spec tree_table_name_a(tree_name()) -> table_name().
tree_table_name_a(A) ->
    case A of
        accounts      -> aec_account_state;
        calls         -> aec_call_state;
        channels      -> aec_channel_state;
        contracts     -> aec_contract_state;
        ns            -> aec_name_service_state;
        ns_cache      -> aec_name_service_cache;
        oracles       -> aec_oracle_state;
        oracles_cache -> aec_oracle_cache
    end.

to_binary(B) when is_binary(B) -> B;
to_binary(L) when is_list(L)   -> iolist_to_binary(L).

%% We do not duplicate the canonical table name in the 'copies'
-spec gced_tables() -> map_of_gced_tables().
gced_tables() ->
    #{
       aec_account_state      => #{tree => accounts , copies => [aec_account_state_1]}
     , aec_call_state         => #{tree => calls    , copies => [aec_call_state_1]}
     , aec_channel_state      => #{tree => channels , copies => [aec_channel_state_1]}
     , aec_contract_state     => #{tree => contracts, copies => [aec_contract_state_1]}
     , aec_name_service_state => #{tree => ns       , copies => [aec_name_service_state_1]}
     , aec_name_service_cache => #{tree => ns_cache , copies => [aec_name_service_cache_1]}
     , aec_oracle_state       => #{tree => oracles  , copies => [aec_oracle_state_1]}
     , aec_oracle_cache       => #{tree => oracles_cache, copies => [aec_oracle_cache_1]}
     }.

note_other_tabs(Ts, Props) ->
    UPs = proplists:get_value(user_properties, Props, []),
    lists:keystore(user_properties, 1, Props,
                   {user_properties, [{aec_db_gc_other_tabs, Ts}|UPs]}).

migrate_tables() -> migrate_tables(all, undefined).

migrate_tables(Tabs) ->
    migrate_tables(Tabs, undefined).

migrate_tables(Tabs0, Rpt) ->
    case backend_mode() of
        #{module := mnesia_rocksdb} ->
            migrate_tables_(Tabs0, Rpt);
        _ ->
            {error, not_rocksdb}
    end.

migrate_tables_(Tabs0, Rpt) ->
    Tabs = case Tabs0 of
               all -> [T || T <- all_standalone_tables()];
               _ when is_list(Tabs0) -> Tabs0
           end,
    T0 = erlang:monotonic_time(second),
    Res = mnesia_rocksdb_admin:migrate_standalone(rocksdb_copies, Tabs, Rpt),
    T1 = erlang:monotonic_time(second),
    {ok, {calendar:seconds_to_daystime(T1 - T0), Res}}.

all_standalone_tables() ->
    maps:fold(
      fun(T, #{type := standalone}, Acc) when is_atom(T) -> [T|Acc];
         (_, _, Acc) -> Acc
      end, [], mnesia_rocksdb_admin:meta()).

tab(Mode0, Record, Attributes, Extra) ->
    Mode = expand_mode(Mode0),
    Type = tab_type(Record),
    Arity = length(Attributes),
    UserProps = opt_rocksdb_props(Mode, Record, Type, Arity,
                                  maps:get(user_properties, Mode, [])),
    UserProps1 = [{vsn, tab_vsn(Record)} | UserProps],
    [ tab_copies(Mode)
    , {type, Type}
    , {attributes, Attributes}
    , {user_properties, UserProps1}
    | Extra
    ].

opt_rocksdb_props(#{module := mnesia_rocksdb}, Tab, Type, Arity, Props) ->
    rocksdb_props(Tab, Type, Arity, Props);
opt_rocksdb_props(_, _, _, _, Props) ->
    Props.

rocksdb_props(Tab, Type, Arity, Props) ->
    [ {access_type, direct}
    , {mrdb_encoding, encoding(Tab, Type, Arity)} | Props].

encoding(aec_chain_state, _, _) -> {sext, {object, term}};
%% encoding(T, _, _) when T==aec_contract_state;
%%                       T==aec_call_state;
%%                       T==aec_oracle_state;
%%                       T==aec_account_state;
%%                       T==aec_channel_state;
%%                       T==aec_name_service_state ->
%%    {raw, {value, raw}};
encoding(_Tab, set, 2) -> {raw, {value, term}};
encoding(_Tab, set, _) -> {raw, {object, term}}.

tab_vsn(_) -> 1.

tab_type(_) -> set.

tab_copies(Mode) when Mode == ram; Mode == disc ->
    tab_copies(expand_mode(Mode));
tab_copies(#{alias := Alias}) -> {Alias, [node()]}.

clear_db() ->
    Tabs = mnesia:system_info(tables) -- [schema],
    ensure_activity(
        async_dirty,
        fun() ->
            lists:map(
                fun(T) ->
                    Keys = all_keys(T),
                    [delete(T, K) || K <- Keys]
                end, Tabs)
        end).

all_keys(Tab) ->
    ?IF_RDB(mrdb:select(Tab, [{'$1',[],[{element,2,'$_'}]}]), mnesia:all_keys(Tab)).

persisted_valid_genesis_block() ->
    case application:get_env(aecore, persist, ?PERSIST) of
        false ->
            true;
        true ->
            ExpectedGH = aec_consensus:get_genesis_hash(),
            %% We make a fully qualified call here to allow for mocking
            case aec_db:get_genesis_hash() of
                undefined ->
                    lager:info("Loaded empty persisted chain"),
                    true;
                ExpectedGH ->
                    true;
                LoadedGH ->
                    lager:warning("Expected genesis block hash ~p, persisted genesis block hash ~p",
                                  [ExpectedGH, LoadedGH]),
                    false
            end
    end.

backend_mode() ->
    case application:get_env(aecore, persist, ?PERSIST) of
        false -> expand_mode(ram);
        true  -> expand_mode(disc)
    end.

disc_backend_mode() ->
    {ok, BackendExpr} =
        aeu_env:find_config([<<"chain">>, <<"db_backend">>], [user_config,
                                                              schema_default,
                                                              {value, <<"mnesia">>}]),
    Backend = select_backend(BackendExpr),
    backend_mode(Backend, #{persist => true}).

%% The `db_backend` config option can have the format
%% "<backend>" | "<platform>:<backend> | "<platform>:<backend> [ | <p1:b1> ]*"
%% The alternatives are matched in order, and the first match is chosen.
%% The <platform> pattern may be "*", which matches any platform.
%%
select_backend(Expr) ->
    {Family, Name} = os:type(),
    FamilyB = atom_to_binary(Family, utf8),
    NameB = atom_to_binary(Name, utf8),
    Alts0 = re:split(Expr, <<"\\h*\\|\\h*">>, [{return,binary}]),
    Alts = [re:split(A, <<"\\h*:\\h*">>, [{return,binary}])
            || A <- Alts0],
    match_alts(Alts, FamilyB, NameB).

%% Platform is determined by `os:type() -> {OSFamily, OSName}`
%% We match on EITHER `OSFamily` or `OSName`, even though you're normally
%% not supposed to match on the name. This is so that we can distinguish
%% MacOS (`{unix,darwin}`) from e.g. linux (usually `{unix,linux}`).
%%
%% It's generally better to match on the OS family.
match_alts([[X,B]|_]      , F, N) when X=:=F; X=:=N -> B;
match_alts([[<<"*">>,B]|_], _, _) -> B;
match_alts([[B]|_]        , _, _) -> B;
match_alts([_|T]          , F, N) -> match_alts(T, F, N);
match_alts([]             , _, _) -> erlang:error(no_matching_backend).

backend_mode(_ , #{persist := false} = M) ->
        M#{ module => mnesia
          , alias => ram_copies
          };
backend_mode(<<"rocksdb">>, #{persist := true } = M) ->
        M#{ module => mnesia_rocksdb
          , alias => rocksdb_copies
          };
backend_mode(<<"mnesia">>, #{persist := true } = M) ->
        M#{ module => mnesia
          , alias => disc_copies
          }.

ensure_transaction(Fun) when is_function(Fun, 0) ->
    ensure_activity(get_backend_module(), transaction, Fun).

ensure_dirty(Fun) when is_function(Fun, 0) ->
    ensure_activity(get_backend_module(), async_dirty, Fun).

ensure_activity(Type, Fun) when is_function(Fun, 0) ->
    ensure_activity(get_backend_module(), Type, Fun).

activity(Type, Fun) when Type == async_dirty;
                         Type == sync_dirty ->
    case use_mrdb_api() of
        true ->
            mrdb:activity(Type, rocksdb_copies, Fun);
        false ->
            mnesia:activity(Type, Fun)
    end.

use_mrdb_api() ->
    persistent_term:get(?PT_DIRECT_API, false).

%% With the direct API Fun runs bare, as mrdb:read joins the caller's context. Only for funs
%% that need no snapshot (one row, or content-addressed nodes) and write only idempotent puts.
read_in_context(Type, Fun) ->
    case use_mrdb_api() of
        true  -> Fun();
        false -> ensure_activity(Type, Fun)
    end.

%% ?t(read(Tab, Key)) minus the transaction: a single row needs no snapshot
read_row(Tab, Key) ->
    read_in_context(transaction, fun() -> read(Tab, Key) end).

ensure_activity(mnesia_rocksdb, Type, Fun) ->
    %% lager:debug("Backend = mnesia_rocksdb, Type = ~p, F = ~p:~p/0",
    %%             [Type, fun_info(Fun,module), fun_info(Fun,name)]),
    case use_mrdb_api() of
        true ->
            direct_api_activity(Type, Fun);
        false ->
            ensure_activity_(mnesia_rocksdb, Type, Fun)
    end;
ensure_activity(Backend, Type, Fun) ->
    ensure_activity_(Backend, Type, Fun).

ensure_activity_(Backend, transaction, Fun) when is_function(Fun, 0) ->
    case get(mnesia_activity_state) of
        undefined ->
            do_transaction(Backend, transaction, Fun);
        {_, _, non_transaction} ->
            %% Transaction inside a dirty context; rely on mnesia to handle it
            do_transaction(Backend, transaction, Fun);
        _ ->
            %% We are already in a transaction.
            Fun()
    end;
ensure_activity_(_Backend, PreferredType, Fun) when is_function(Fun, 0) ->
    case get(mnesia_activity_state) of
        undefined ->
            mnesia:activity(PreferredType, Fun);
        _ ->
            Fun()
    end.

direct_api_activity(Type, Fun) ->
    case mrdb:current_context() of
        undefined ->
            case get(mnesia_activity_state) of
                undefined ->
                    mrdb_activity(Type, Fun);
                {_, _, non_transaction} ->
                    mrdb_activity(Type, Fun);
                _ ->
                    Fun()
            end;
        #{activity := #{type := tx}} ->
            Fun();
        #{activity := #{type := batch}} ->
            Fun();
        _ when Type == async_dirty; Type == sync_dirty ->
            Fun();
        _ ->
            mrdb_activity(Type, Fun)
    end.

do_transaction(mnesia_rocksdb, transaction, Fun) ->
    try mnesia:activity(transaction, fun() ->
                                             bypass_on_commit( Fun() )
                                     end)
    catch
        exit:{aborted, {throw, {bypass, R}}} ->
            R
    end;
do_transaction(_BackendMod, Type, Fun) ->
    mnesia:activity(Type, Fun).

bypass_on_commit(R) ->
    case persistent_term:get(?PT_BYPASS, no_bypass) of
        rocksdb ->
            {mnesia, _, {tidstore, TStore, _, _}} = get(mnesia_activity_state),
            try mrdb:activity(
                  batch, rocksdb_copies,
                  fun() -> walk_tstore(TStore, {[], []}) end) of
                {[], []} ->
                    %% If there is nothing to commit
                    %% aborting the transaction will be faster than going through commit protocols and checkpointing in mnesia
                    throw({bypass, R});
                {Found, NotFound} ->
                    case NotFound of
                        [] -> throw({bypass, R});
                        _ ->
                            %% When not all data was bypassed then log what was not bypassed
                            lager:debug("Missed tables in mnesia bypass: ~p\n", [NotFound]),
                            %% Fixup the transaction store as we have still data left to write :P
                            lists:foreach(
                              fun(E) -> ets:delete(TStore, E) end, Found),
                            R
                    end
            catch
                error:Reason:ST ->
                    lager:info("BYPASS CAUGHT error:~p / ~p", [Reason, ST]),
                    error(Reason);
                exit:Reason:ST ->
                    lager:info("BYPASS CAUGHT exit:~p / ~p", [Reason, ST]),
                    exit(Reason)
            end;
        Other ->
            lager:debug("?PT_BYPASS -> ~p", [Other]),
            R
    end.

walk_tstore(TStore, Ref) ->
    ets:foldl(fun walk_tstore_/2, Ref, TStore).

walk_tstore_({{locks, _, _}, _}, Acc) -> Acc;
walk_tstore_({nodes, _}, Acc) -> Acc;
walk_tstore_({{Table, _Key}, Val, write} = E, {F, NF}) ->
    case mrdb_get_ref(Table) of
        undefined ->
            {F, [E | NF]};
        R ->
            mrdb:insert(R, Val),
            {[E | F], NF}
    end;
walk_tstore_({{Table, Key}, _, delete} = E, {F, NF}) ->
    case mrdb_get_ref(Table) of
        undefined ->
            {F, [E | NF]};
        R ->
            mrdb:delete(R, Key),
            {[E | F], NF}
    end.

%% fun_info(F, K) ->
%%     {K, V} = erlang:fun_info(F, K),
%%     V.

mrdb_activity(T, Fun) ->
    Type = case T of
               _ when T == tx;
                      T == transaction;
                      T == sync_transaction ->
                   {tx, #{retries => {0,50}}};
               _  ->
                   T
           end,
    mrdb:activity(Type, rocksdb_copies, Fun).

%% ======================================================================
%% mnesia access wrappers
-spec read(atom(), term()) -> [tuple()].
read(Tab, Key) ->
    ?IF_RDB(mrdb:read(Tab, Key), mnesia:read(Tab, Key)).

dirty_read(Tab, Key) ->
    ?IF_RDB(mrdb:read(Tab, Key), mnesia:dirty_read(Tab, Key)).

index_read(Tab, IxVal, Ix) ->
    ?IF_RDB(mrdb:index_read(Tab, IxVal, Ix), mnesia:index_read(Tab, IxVal, Ix)).

write(Obj) ->
    write(element(1, Obj), Obj, write).

write(Tab, Obj, LockKind) ->
    ?IF_RDB(mrdb:insert(Tab, Obj), mnesia:write(Tab, Obj, LockKind)).

delete(Tab, Key) ->
    delete(Tab, Key, write).

delete(Tab, Key, LockKind) ->
    ?IF_RDB(mrdb:delete(Tab, Key), mnesia:delete(Tab, Key, LockKind)).

dirty_select(Tab, Pat) ->
    ?IF_RDB(mrdb:select(Tab, Pat), mnesia:dirty_select(Tab, Pat)).

select(Cont) ->
    ?IF_RDB(mrdb:select(Cont), mnesia:select(Cont)).

select(Tab, Pat) ->
    ?IF_RDB(mrdb:select(Tab, Pat), mnesia:select(Tab, Pat)).

select(Tab, Pat, Limit, LockKind) ->
    ?IF_RDB(mrdb:select(Tab, Pat, Limit), mnesia:select(Tab, Pat, Limit, LockKind)).

foldl(Fun, InitAcc, Tab) ->
    ?IF_RDB(mrdb:fold(Tab, Fun, InitAcc, [{'_',[],['$_']}]),
            mnesia:foldl(Fun, InitAcc, Tab)).

dirty_first(Tab) ->
    ?IF_RDB(mrdb:first(Tab), mnesia:dirty_first(Tab)).

clear_table(Tab) ->
    ?IF_RDB(mrdb:clear_table(Tab), mnesia:clear_table(Tab)).

%%
%% ======================================================================
-spec write_block(aec_blocks:block()) -> ok.
write_block(Block) ->
    Header = aec_blocks:to_header(Block),
    {ok, Hash} = aec_headers:hash_header(Header),
    write_block(Block, Hash).

-spec write_block(aec_blocks:block(), aec_hash:hash()) -> ok.
write_block(Block, Hash) ->
    Header = aec_headers:strip_extra(aec_blocks:to_header(Block)),
    Height = aec_headers:height(Header),

    case aec_blocks:type(Block) of
        key ->
            Headers = #aec_headers{ key = Hash
                                  , value = Header
                                  , height = Height },
            ?t(begin
                   write(Headers),
                   write(#aec_chain_state{key = {key_header, Height, Hash}, value = Header})
               end);
        micro ->
            Txs = aec_blocks:txs(Block),
            SignedTxs = [#aec_signed_tx{key = aetx_sign:hash(STx), value = STx} || STx <- Txs],
            ?t(begin
                   TxHashes = [begin
                                   write(SignedTx),
                                   SignedTx#aec_signed_tx.key
                               end || SignedTx <- SignedTxs],
                   Block1 = #aec_blocks{ key = Hash
                                       , txs = TxHashes
                                       , pof = aec_blocks:pof(Block) },
                   Headers = #aec_headers{ key = Hash
                                         , value = Header
                                         , height = Height },
                   write(Block1),
                   write(Headers)
               end)
    end.

-spec get_block(binary()) -> aec_blocks:block().
get_block(Hash) ->
    ?t(begin
           [#aec_headers{value = DBHeader}] =
               read(aec_headers, Hash),
           Header = aec_headers:from_db_header(DBHeader),
           case aec_headers:type(Header) of
               key ->
                   aec_blocks:new_key_from_header(Header);
               micro ->
                   [#aec_blocks{txs = TxHashes, pof = PoF}] =
                       read(aec_blocks, Hash),
                   Txs = [begin
                              [#aec_signed_tx{value = DBSTx}] =
                                  read(aec_signed_tx, TxHash),
                              aetx_sign:from_db_format(DBSTx)
                          end || TxHash <- TxHashes],
                   aec_blocks:new_micro_from_header(Header, Txs, PoF)
           end
       end).

find_block_tx_hashes(Hash) ->
    case read_row(aec_blocks, Hash) of
        [#aec_blocks{txs = TxHashes}] -> {value, TxHashes};
        [] -> none
    end.

get_header(Hash) ->
    [#aec_headers{value = DBHeader}] = read_row(aec_headers, Hash),
    aec_headers:from_db_header(DBHeader).

has_block(Hash) ->
    case read_row(aec_headers, Hash) of
        [] -> false;
        [_] -> true
    end.

-spec find_block(binary()) -> 'none' | {'value', aec_blocks:block()}.
find_block(Hash) ->
    ?t(case read(aec_headers, Hash) of
           [#aec_headers{value = DBHeader}] ->
               Header = aec_headers:from_db_header(DBHeader),
               case aec_headers:type(Header) of
                   key   -> {value, aec_blocks:new_key_from_header(Header)};
                   micro ->
                       [#aec_blocks{txs = TxHashes, pof = PoF}]
                           = read(aec_blocks, Hash),
                       Txs = [begin
                                  [#aec_signed_tx{value = DBSTx}] =
                                      read(aec_signed_tx, TxHash),
                                  aetx_sign:from_db_format(DBSTx)
                              end || TxHash <- TxHashes],
                       {value, aec_blocks:new_micro_from_header(Header, Txs, PoF)}
               end;
           [] -> none
       end).

-spec get_block_from_micro_header(binary(), aec_headers:micro_header()) -> aec_blocks:micro_block().
get_block_from_micro_header(Hash, MicroHeader) ->
    aec_headers:assert_micro_header(MicroHeader),
    ?t(begin
        [#aec_blocks{txs = TxHashes, pof = PoF}] = read(aec_blocks, Hash),
        Txs = [begin
                  [#aec_signed_tx{value = DBSTx}] =
                      read(aec_signed_tx, TxHash),
                  aetx_sign:from_db_format(DBSTx)
              end || TxHash <- TxHashes],
        aec_blocks:new_micro_from_header(MicroHeader, Txs, PoF)
       end).

-spec find_key_block(binary()) -> 'none' | {'value', aec_blocks:key_block()}.
find_key_block(Hash) ->
    case read_row(aec_headers, Hash) of
        [#aec_headers{value = DBHeader}] ->
            Header = aec_headers:from_db_header(DBHeader),
            case aec_headers:type(Header) of
                key   -> {value, aec_blocks:new_key_from_header(Header)};
                micro -> none
            end;
        [] -> none
    end.

-spec find_header(binary()) -> 'none' | {'value', aec_headers:header()}.
find_header(Hash) ->
    case read_row(aec_headers, Hash) of
        [#aec_headers{value = DBHeader}] -> {value, aec_headers:from_db_header(DBHeader)};
        [] -> none
    end.

%% Dirty dirty reads bypass mnesia entirely for some backends
%% This yields observable performance improvements for the rocksdb backend
-define(dirty_dirty_read(TABLE, KEY),
    begin
        case get_backend_module() of
            mnesia_rocksdb ->
                mrdb:read(TABLE, KEY);
            _ ->
                %% Otherwise let mnesia handle it
                dirty_read(TABLE, KEY)
        end
    end).

-spec dirty_find_header(binary()) -> 'none' | {'value', aec_headers:header()}.
dirty_find_header(Hash) ->
    case ?dirty_dirty_read(aec_headers, Hash) of
        [#aec_headers{value = DBHeader}] -> {value, aec_headers:from_db_header(DBHeader)};
        [] -> none
    end.

-spec find_headers_at_height(pos_integer()) -> [aec_headers:header()].
find_headers_at_height(Height) when is_integer(Height), Height >= 0 ->
    ?t([aec_headers:from_db_header(H) || #aec_headers{value = H}
                 <- index_read(aec_headers, Height, height)]).

-spec find_headers_and_hash_at_height(pos_integer()) ->
                                             [{binary(), aec_headers:header()}].
find_headers_and_hash_at_height(Height) when is_integer(Height), Height >= 0 ->
    ?t([{K, aec_headers:from_db_header(H)} || #aec_headers{key = K, value = H}
                 <- index_read(aec_headers, Height, #aec_headers.height)]).

%% When benchmarked on an cloud SSD it is faster then mnesia:index_read followed by filter
-spec find_key_headers_and_hash_at_height(pos_integer()) -> [{binary(), aec_headers:key_header()}].
find_key_headers_and_hash_at_height(Height) when is_integer(Height), Height >= 0 ->
    case persistent_term:get(?PT_MIGRATION_KEY_HEADERS, done) of
        in_progress ->
            R = dirty_select(aec_headers, [{ #aec_headers{key = '_',
                                                          value = '$1',
                                                          height = Height}
                                           , [{'=:=', {element, 1, '$1'}, key_header}]
                                           , ['$_']}]),
            [{Hash, aec_headers:from_db_header(Header)}
             || #aec_headers{key = Hash, value = Header} <- R];
        done ->
            case mrdb_get_ref(aec_chain_state) of
                undefined ->
                    R = dirty_select(aec_chain_state,
                                     [{#aec_chain_state{key = {key_header, Height, '_'},
                                                        value = '_'}
                                      , []
                                      , ['$_']}]),
                    [{Hash, aec_headers:from_db_header(Header)}
                     || #aec_chain_state{key = {key_header, _, Hash}, value = Header} <- R];
                Ref ->
                    %% slight reduction of overhead if using the rocksdb backend
                    rocks_iterate_from_to(
                      fun({_, _, Hash}, V, Acc) ->
                              [{Hash, aec_headers:from_db_header(element(3, V))} | Acc]
                      end, [], Ref, {key_header, Height, '_'}, {key_header, Height+1, '_'})
            end
    end.

rocks_iterate_from_to(Fun, Acc, Ref, From, To) ->
    ToPfx = sext:prefix(To),
    mrdb:with_rdb_iterator(
      Ref, fun(I) ->
                   rocks_iterate_from_to_loop(
                     I, ToPfx, mrdb:rdb_iterator_move(I, sext:prefix(From)), Fun, Acc)
           end, [{iterate_upper_bound, ToPfx}]).

rocks_iterate_from_to_loop(I, ToBin, {ok, K, V}, Fun, Acc) when ToBin > K ->
    %% We don't bother to stuff the key in the record. If the fun makes use of the key,
    %% this will end badly.
    Acc1 = Fun(sext:decode(K), binary_to_term(V), Acc),
    rocks_iterate_from_to_loop(I, ToBin, mrdb:rdb_iterator_move(I, next), Fun, Acc1);
rocks_iterate_from_to_loop(_, _, _Other, _, Acc) ->
    Acc.

find_discovered_pof(Hash) ->
    case read_row(aec_discovered_pof, Hash) of
        [#aec_discovered_pof{value = PoF}] -> {value, PoF};
        [] -> none
    end.

write_discovered_pof(Hash, PoF) ->
    ?t(write(#aec_discovered_pof{key = Hash, value = PoF})).

write_block_state(Hash, Trees, AccDifficulty, ForkId, Fees, Fraud) ->
    ?t(begin
           Trees1 = aec_trees:serialize_for_db(aec_trees:commit_to_db(Trees)),
           BlockState = #aec_block_state{ key = Hash
                                        , value = Trees1
                                        , difficulty = AccDifficulty
                                        , fork_id = ForkId
                                        , fees = Fees
                                        , fraud = Fraud },
           write(BlockState)
       end).

update_trees_and_block_state(Hash, Trees) ->
    ensure_transaction(
      fun() ->
              [#aec_block_state{} = St] =
                  read(aec_block_state, Hash),
              Trees1 = aec_trees:serialize_for_db(
                         aec_trees:commit_to_db(Trees)),
              BlockState = St#aec_block_state{ value = Trees1 },
              write(BlockState)
      end).

-spec secondary_state_tab(tree_name()) -> table_name().
secondary_state_tab(Tree) ->
    Tab = tree_table_name(Tree),
    Prim = primary_state_tab(Tree),
    secondary_state_tab_(Tab, Prim).

secondary_state_tab_(Tab, Prim) ->
    #{copies := Cs} = maps:get(Tab, gced_tables()),
    [Secondary] = [Tab|Cs] -- [Prim],
    Secondary.

-spec primary_state_tab(tree_name()) -> table_name().
primary_state_tab(Tree) ->
    persistent_term:get(?PT_PRIMARY_STATE_TAB(Tree)).

set_primary_state_tab(Tree, Tab) ->
    lager:debug("Set Primary (~p) -> ~p", [Tree, Tab]),
    persistent_term:put(?PT_PRIMARY_STATE_TAB(Tree), Tab).

-spec gc_enabled(tree_name()) -> false | {true, {table_name(), table_name()}}.
gc_enabled(Tree) ->
    try primary_state_tab(Tree) of
        Prim ->
            Tab = tree_table_name(Tree),
            {true, {Prim, secondary_state_tab_(Tab, Prim)}}
    catch
        error:_ ->
            false
    end.

write_last_gc_switch(Height) ->
    lager:debug("Last GC height: ~p", [Height]),
    ?t(write(#aec_chain_state{key = last_gc_switch, value = Height})).

read_last_gc_switch() ->
    read_last_gc_switch(0).

read_last_gc_switch(Default) ->
    R = case read_row(aec_chain_state, last_gc_switch) of
            [] ->
                Default;
            [#aec_chain_state{value = Height}] ->
                Height
        end,
    lager:debug("<-- last GC Height: ~p", [R]),
    R.

write_last_gc_scan(Value) ->
    lager:debug("Last complete GC scan: ~p", [Value]),
    ?t(write(#aec_chain_state{key = last_gc_scan, value = Value})).

read_last_gc_scan() ->
    R = case read_row(aec_chain_state, last_gc_scan) of
            [] ->
                error;
            [#aec_chain_state{value = Value}] ->
                {ok, Value}
        end,
    lager:debug("<-- last height of complete GC scan: ~p", [R]),
    R.

-spec make_primary_state_tab(tree_name(), table_name()) -> ok.
make_primary_state_tab(Tree, P) ->
    lager:debug("New primary for ~p: ~p", [Tree, P]),
    Tab = tree_table_name(Tree),
    case maps:find(Tab, gced_tables()) of
        {ok, #{copies := Tabs}} ->
            case P =:= Tab orelse lists:member(P, Tabs) of
                true ->
                    ?t(write(#aec_chain_state{key = {primary_state_tab, Tree}, value = P}));
                false ->
                    error({not_a_state_tab_candidate, {Tree, P}})
            end,
            cache_primary_state_tab(Tree, P),
            lager:debug("cached primary (~p): ~p", [Tree, primary_state_tab(Tree)]);
        error ->
            error({not_a_gced_state_tab, Tree})
    end.

cache_primary_state_tabs() ->
    lager:debug("Caching primary for gced tabs", []),
    maps:fold(
      fun(T, #{tree := Tree, copies := _}, _) ->
              Key = {primary_state_tab, Tree},
              case dirty_get_chain_state_value(Key) of
                  undefined ->
                      ?t(write(#aec_chain_state{key = Key, value = T})),
                      cache_primary_state_tab(Tree, T);
                  P ->
                      cache_primary_state_tab(Tree, P)
              end,
              ok
      end, ok, gced_tables()).

-spec cache_primary_state_tab(tree_name(), table_name()) -> ok.
cache_primary_state_tab(T, P) ->
    lager:debug("Caching primary for ~p: ~p", [T, P]),
    set_primary_state_tab(T, P).

write_genesis_hash(Hash) when is_binary(Hash) ->
    ?t(write(#aec_chain_state{key = genesis_hash, value = Hash})).

write_top_block_node(Hash, Hdr) when is_binary(Hash) ->
    ?t(write(#aec_chain_state{key = top_block_node, value = #{ hash => Hash
                                                             , header => Hdr} })).

write_finalized_height(0) ->
    lager:debug("clearing finalized height", []),
    ?t(delete(aec_chain_state, finalized_height, write));
write_finalized_height(Height) when is_integer(Height), Height > 0 ->
    lager:debug("Height = ~p", [Height]),
    ?t(write(#aec_chain_state{key = finalized_height, value = Height})).

mark_chain_end_hash(Hash) when is_binary(Hash) ->
    ?t(write(#aec_chain_state{key = {end_block_hash, Hash}, value = []})).

unmark_chain_end_hash(Hash) when is_binary(Hash) ->
    ?t(delete(aec_chain_state, {end_block_hash, Hash}, write)).

find_chain_end_hashes() ->
    dirty_select(aec_chain_state, [{ #aec_chain_state{key = {end_block_hash, '$1'}, _ = '_'}, [], ['$1'] }]).

start_chain_migration(Key) ->
    %% Writes occur before the error store is initialized - if error keys are present then this will crash
    %% Fortunately this write will be correctly handled by the rocksdb bypass logic
    ?t(write(#aec_chain_state{key = {chain_migration_lock, Key}, value = lock})),
    persistent_term:put(?PT_CHAIN_MIGRATION(Key), in_progress).

finish_chain_migration(Key) ->
    ?t(delete(aec_chain_state, {chain_migration_lock, Key}, write)),
    persistent_term:erase(?PT_CHAIN_MIGRATION(Key)).

-spec chain_migration_status(atom()) -> in_progress | done.
chain_migration_status(Key) ->
    case read_row(aec_chain_state, {chain_migration_lock, Key}) of
        [#aec_chain_state{}] -> in_progress;
        _ -> done
    end.

write_signal_count(Hash, Count) when is_binary(Hash), is_integer(Count) ->
    ?t(write(#aec_signal_count{key = Hash, value = Count})).

get_genesis_hash() ->
    get_chain_state_value(genesis_hash).

get_top_block_hash() ->
    case get_chain_state_value(top_block_node) of
        #{hash := Hash} ->
            Hash;
        undefined ->
            undefined
    end.

get_top_block_node() ->
    case get_chain_state_value(top_block_node) of
        #{ header := Header, hash := Hash} ->
            NewHeader = aec_headers:from_db_header(Header),
            #{ header => NewHeader, hash => Hash};
        undefined -> undefined
    end.

dirty_get_top_block_node() ->
    case dirty_get_chain_state_value(top_block_node) of
        #{ header := Header, hash := Hash} ->
            NewHeader = aec_headers:from_db_header(Header),
            #{ header => NewHeader, hash => Hash};
        undefined -> undefined
    end.

%% Some migration code: Ideally, top_block_node is there, and we're done.
%% If not, we should find top_block_hash. Fetch the corresponding
%% header, delete the obsolete top_block_hash and put in the new top_block_node.
%% We do not update the top block in the DB if it is there, the next top block
%% will be of the latest version and the get_top_block_node function converts
%% on the fly.
convert_top_block_entry() ->
    ?t(convert_top_block_entry_()).

convert_top_block_entry_() ->
    case get_chain_state_value(top_block_node) of
        undefined ->
            case get_chain_state_value(top_block_hash) of
                undefined ->
                    ok;
                Hash ->
                    case find_header(Hash) of
                        {value, Header} ->
                            delete_chain_state_value(top_block_hash),
                            write_top_block_node(Hash, Header),
                            #{ hash => Hash
                             , header => Header };
                        none ->
                            weird
                    end
            end;
        _Node ->
            ok
    end.

get_finalized_height() ->
    get_chain_state_value(finalized_height).

dirty_get_finalized_height() ->
    dirty_get_chain_state_value(finalized_height).

get_block_state(Hash) ->
    get_block_state(Hash, false).

get_block_state(Hash, DirtyBackend) ->
    DeserializeFun =
        fun(Trees) ->
           aec_trees:deserialize_from_db(Trees, DirtyBackend)
        end,
    get_block_state_(Hash, DeserializeFun).

get_block_state_partial(Hash, DirtyBackend, Elements) ->
    DeserializeFun =
        fun(Trees) ->
            aec_trees:deserialize_from_db_partial(Trees, DirtyBackend,
                                                  Elements)
        end,
    get_block_state_(Hash, DeserializeFun).

get_block_state_(Hash, DeserializeFun) ->
    [#aec_block_state{value = Trees}] = read_row(aec_block_state, Hash),
    DeserializeFun(Trees).

find_block_state(Hash) ->
    find_block_state(Hash, false).

find_block_state(Hash, DirtyBackend) ->
    DeserializeFun =
        fun(Trees) ->
            aec_trees:deserialize_from_db(Trees, DirtyBackend)
        end,
    find_block_state_(Hash, DeserializeFun).

find_block_state_partial(Hash, DirtyBackend, Elements) ->
    DeserializeFun =
        fun(Trees) ->
            aec_trees:deserialize_from_db_partial(Trees, DirtyBackend,
                                                  Elements)
        end,
    find_block_state_(Hash, DeserializeFun).

find_block_state_(Hash, DeserializeFun) ->
    case read_row(aec_block_state, Hash) of
        [#aec_block_state{value = Trees}] ->
            {value, DeserializeFun(Trees)};
        [] -> none
    end.

find_block_difficulty(Hash) ->
    case read_row(aec_block_state, Hash) of
        [#aec_block_state{difficulty = D}] -> {value, D};
        [] -> none
    end.

find_block_fees(Hash) ->
    case read_row(aec_block_state, Hash) of
        [#aec_block_state{fees = F}] -> {value, F};
        [] -> none
    end.

find_block_fork_id(Hash) ->
    case read_row(aec_block_state, Hash) of
        [#aec_block_state{fork_id = F}] -> {value, F};
        [] -> none
    end.

find_block_fraud_status(Hash) ->
    case read_row(aec_block_state, Hash) of
        [#aec_block_state{fraud = FS}] -> {value, FS};
        [] -> none
    end.

find_block_state_and_data(Hash) ->
    find_block_state_and_data(Hash, false).

find_block_state_and_data(Hash, DirtyBackend) ->
    case read_row(aec_block_state, Hash) of
        [#aec_block_state{value = Trees, difficulty = D,
                          fork_id = FId, fees = Fees,
                          fraud = Fraud}] ->
            {value, aec_trees:deserialize_from_db(Trees, DirtyBackend), D, FId, Fees, Fraud};
        [] -> none
    end.

new_tree_context(Mode, Tree) when Mode == dirty;
                                  Mode == transaction ->
    ActivityType = case Mode of
                       dirty -> async_dirty;
                       transaction -> transaction
                   end,
    Res = case gc_enabled(Tree) of
              {true, {Primary, Secondary}} ->
                  Record = mnesia:table_info(Primary, record_name),
                  #tree_gc{ primary   = Primary
                          , secondary = Secondary
                          , record    = Record
                          , mode      = ActivityType };
              false ->
                  Tab = tree_table_name(Tree),
                  #tree{ table = Tab
                       , mode  = ActivityType }
          end,
    Res.

%% Behaves like gb_trees:lookup(Key, Tree).
-spec lookup_tree_node(hash(), tree_context()) -> none | {value, value()}.
lookup_tree_node(Hash, Ctxt) ->
    lookup_tree_node_legacy(Hash, Ctxt).

lookup_tree_node_legacy(Hash, #tree{table = T, mode = ActivityType}) ->
    read_in_context(ActivityType,
                    fun() ->
                            lookup_tree_node_(Hash, T, T)
                    end);
lookup_tree_node_legacy(Hash, #tree_gc{ primary   = Prim
                                      , secondary = Sec
                                      , record    = Rec
                                      , mode      = ActivityType }) ->
    read_in_context(ActivityType,
                    fun() ->
                            case lookup_tree_node_(Hash, Prim, Rec) of
                                {value, _} = Res ->
                                    Res;
                                none ->
                                    case lookup_tree_node_(Hash, Sec, Rec) of
                                        none ->
                                            none;
                                        {value, V} = Res ->
                                            promote_tree_node(Hash, V, Prim, Rec),
                                            Res
                                    end
                            end
                    end).

%% This version takes a map (context) as 3rd argument and returns the result as part
%% of that map, together with information on whether the node was promoted.
lookup_tree_node(Hash, #tree{table = T, mode = ActivityType}, Map) when is_map(Map) ->
    read_in_context(ActivityType,
                    fun() ->
                            Map#{result => lookup_tree_node_(Hash, T, T),
                                 source => T}
                    end);
lookup_tree_node(Hash, #tree_gc{ primary   = Prim
                               , secondary = Sec
                               , record    = Rec
                               , mode      = ActivityType }, Map) when is_map(Map) ->
    read_in_context(ActivityType,
                    fun() ->
                            case lookup_tree_node_(Hash, Prim, Rec) of
                                {value, _} = Res ->
                                    Map#{result => Res, source => Prim, promoted => false};
                                none ->
                                    case lookup_tree_node_(Hash, Sec, Rec) of
                                        none ->
                                            Map#{result => none,
                                                 source => Sec,
                                                 promoted => false};
                                        {value, V} = Res ->
                                            promote_tree_node(Hash, V, Prim, Rec),
                                            Map#{result => Res,
                                                 source => Prim,
                                                 promoted => true}
                                    end
                            end
                    end).

lookup_tree_node_(Hash, T, Rec) ->
    case read(T, Hash) of
        [Obj] ->
            Value = get_tree_value(Rec, Obj),
            case db_safe_access() of
                true  -> case aec_hash:hash(header, aeser_rlp:encode(Value)) of
                             Hash -> ok;
                             Hash1 ->
                                 error({corrupted_db_node, {expected, Hash, got, Hash1}})
                         end;
                false -> ok
            end,
            {value, Value};
        []    -> none
    end.

get_tree_value(Rec, {Rec, _, Value}) ->
    Value.

node_is_in_primary(Hash, #tree_gc{ primary = Prim
                                 , mode = ActivityType }) ->
    read_in_context(ActivityType,
                    fun() ->
                            case read(Prim, Hash) of
                                [_] ->
                                    true;
                                [] ->
                                    false
                            end
                    end).

%% Behaves similary to gb_trees:enter(Key, Value, Tree) (but different return value)
-spec enter_tree_node(hash(), binary(), tree_context()) -> ok.
enter_tree_node(Hash, Value, #tree{table = T, mode = ActivityType}) ->
    ensure_activity(ActivityType,
                    fun() ->
                            enter_tree_node_(Hash, Value, T, T)
                    end);
enter_tree_node(Hash, Value, #tree_gc{ primary = Prim
                                     , record  = Rec
                                     , mode    = ActivityType }) ->
    ensure_activity(ActivityType,
                    fun() ->
                            enter_tree_node_(Hash, Value, Prim, Rec)
                    end).

enter_tree_node_(Hash, Value, Tab, Rec) ->
    Obj = mk_record(Rec, Hash, Value),
    ?t(write(Tab, Obj, write)).

%% Promotion is always dirty. For one thing, we don't want to ever roll back,
%% and the data is immutable anyway.
promote_tree_node(Hash, Value, Tab, Rec) ->
    Obj = mk_record(Rec, Hash, Value),
    ok = write(Tab, Obj, write).

mk_record(aec_account_state     , K, V) -> #aec_account_state{key = K, value = V};
mk_record(aec_call_state        , K, V) -> #aec_call_state{key = K, value = V};
mk_record(aec_channel_state     , K, V) -> #aec_channel_state{key = K, value = V};
mk_record(aec_contract_state    , K, V) -> #aec_contract_state{key = K, value = V};
mk_record(aec_name_service_state, K, V) -> #aec_name_service_state{key = K, value = V};
mk_record(aec_name_service_cache, K, V) -> #aec_name_service_cache{key = K, value = V};
mk_record(aec_oracle_state      , K, V) -> #aec_oracle_state{key = K, value = V};
mk_record(aec_oracle_cache      , K, V) -> #aec_oracle_cache{key = K, value = V}.


get_chain_state_value(Key) ->
    case read_row(aec_chain_state, Key) of
        [#aec_chain_state{value = Value}] ->
            Value;
        _ ->
            undefined
    end.

delete_chain_state_value(Key) ->
    ?t(delete(aec_chain_state, Key)).

dirty_get_chain_state_value(Key) ->
    case ?dirty_dirty_read(aec_chain_state, Key) of
        [#aec_chain_state{value = Value}] ->
            Value;
        [] ->
            undefined
    end.

gc_tx(TxHash) ->
    ?t(case find_tx_location(TxHash) of
           BlockHash when is_binary(BlockHash) ->
               {error, BlockHash};
           mempool ->
               delete(aec_tx_pool, TxHash);
           none ->
               ok;
           not_found ->
               {error, tx_not_found}
       end).

get_signed_tx(Hash) ->
    [#aec_signed_tx{value = DBSTx}] = read_row(aec_signed_tx, Hash),
    aetx_sign:from_db_format(DBSTx).

dirty_get_signed_tx(Hash) ->
    case ?dirty_dirty_read(aec_signed_tx, Hash) of
        [#aec_signed_tx{value = DBSTx}] -> {ok, aetx_sign:from_db_format(DBSTx)};
        [] -> none
    end.

find_signed_tx(Hash) ->
    case read_row(aec_signed_tx, Hash) of
        []                            -> none;
        [#aec_signed_tx{value = DBSTx}] -> {value, aetx_sign:from_db_format(DBSTx)}
    end.

find_signal_count(Hash) ->
    case read_row(aec_signal_count, Hash) of
        [#aec_signal_count{value = Count}] ->
            {value, Count};
        [] ->
            none
    end.

add_tx_location(STxHash, BlockHash) when is_binary(STxHash),
                                         is_binary(BlockHash) ->
    ?t(write(#aec_tx_location{key = STxHash, value = BlockHash})).

remove_tx_location(TxHash) when is_binary(TxHash) ->
    ?t(delete(aec_tx_location, TxHash)).

find_tx_location(STxHash) ->
    ?t(case read(aec_tx_location, STxHash) of
           [] ->
               case read(aec_tx_pool, STxHash) of
                   [] -> case read(aec_signed_tx, STxHash) of
                             [] -> not_found;
                             [_] -> none
                         end;
                   [_] -> mempool
               end;
           [#aec_tx_location{value = BlockHash}] -> BlockHash
       end).

-spec find_tx_with_location(binary()) ->
                                   'none'
                                 | {'mempool', aetx_sign:signed_tx()}
                                 | {binary(), aetx_sign:signed_tx()}.
find_tx_with_location(STxHash) ->
    ?t(case read(aec_signed_tx, STxHash) of
           [#aec_signed_tx{value = DBSTx}] ->
               case read(aec_tx_location, STxHash) of
                   [] ->
                       case read(aec_tx_pool, STxHash) of
                           [] -> none;
                           [_] -> {mempool, aetx_sign:from_db_format(DBSTx)}
                       end;
                   [#aec_tx_location{value = BlockHash}] ->
                       {BlockHash, aetx_sign:from_db_format(DBSTx)}
               end;
           [] -> none
       end).

remove_tx(TxHash) ->
    ?t(begin
           remove_tx_location(TxHash),
           delete(aec_signed_tx, TxHash)
       end).

add_tx(STx) ->
    Hash = aetx_sign:hash(STx),
    ?t(case read(aec_signed_tx, Hash) of
           [#aec_signed_tx{value = STx}] ->
              case read(aec_tx_location, Hash) of
                   [] -> %% the transaction had either been GCed or is in mempool
                      add_tx_hash_to_mempool(Hash), %% ensure in mempool
                      {ok, Hash};
                   [_] -> {error, already_exists}
              end;
           [] ->
               Obj = #aec_signed_tx{key = Hash, value = STx},
               write(Obj),
               add_tx_hash_to_mempool(Hash),
               {ok, Hash}
       end).

add_tx_hash_to_mempool(TxHash) when is_binary(TxHash) ->
    ?t(write(#aec_tx_pool{key = TxHash, value = ?TX_IN_MEMPOOL})).

is_in_tx_pool(TxHash) ->
    read_row(aec_tx_pool, TxHash) =/= [].

remove_tx_from_mempool(TxHash) when is_binary(TxHash) ->
    ?t(delete(aec_tx_pool, TxHash)).

fold_mempool(FunIn, InitAcc) ->
    Fun = fun(#aec_tx_pool{key = Hash}, Acc) ->
                  FunIn(Hash, Acc)
          end,
    ?t(foldl(Fun, InitAcc, aec_tx_pool)).

%% start phase hook to load the database

load_database() ->
    lager:debug("load_database()", []),
    ok = wait_for_tables(),
    lager:debug("tables loaded", []),
    convert_top_block_entry(),
    lager:debug("top block entry converted", []),
    cache_primary_state_tabs(),
    prepare_mnesia_bypass().

wait_for_tables() ->
    Tabs = mnesia:system_info(tables) -- [schema],
    wait_for_tables(Tabs).

wait_for_tables(Tabs) ->
    lager:debug("wait_for_tables (~p)", [Tabs]),
    wait_for_tables(Tabs, 0, _TimePeriods = 5, _MaxWait = 60).

wait_for_tables(Tabs, Sofar, Period, Max) when Sofar < Max ->
    case mnesia:wait_for_tables(Tabs, timer:minutes(Period)) of
        ok ->
            ok;
        {timeout, NotLoaded} ->
            lager:warning("Tables not loaded after ~p minutes: ~p",
                          [Period, NotLoaded]),
            wait_for_tables(NotLoaded, Sofar + Period, Period, Max)
    end;
wait_for_tables(Tabs, Sofar, _, _) ->
    lager:error("Tables not loaded after ~p minutes: ~p", [Sofar, Tabs]),
    %% This is serious and user intervention needed. Stop the system instead
    %% of keeping retrying, but also raise an error for the crash log.
    init:stop(),
    erlang:error({tables_not_loaded, Tabs}).

%% Prepare bypass
prepare_mnesia_bypass() ->
    lager:debug("preparing bypass", []),
    Tabs = mnesia:system_info(tables) -- [schema],
    case [T || T <- Tabs,
               mrdb_get_ref(T) =/= undefined] of
        [] ->
            lager:debug("No bypass", []),
            %% Check whether we can bypass mnesia in some cases
            persistent_term:erase(?PT_BYPASS); %% TODO: add leveled backend here
        [_|_] ->
            case can_enable_direct_access() of
                true ->
                    persistent_term:put(?PT_DIRECT_API, true);
                false ->
                    case aeu_env:find_config([<<"chain">>, <<"db_commit_bypass">>], [ user_config
                                                                                    , schema_default
                                                                                    , {value, true} ]) of
                        {ok, true} ->
                            lager:info("Enabling bypass for rocksdb", []),
                            persistent_term:put(?PT_BYPASS, rocksdb);
                        _ ->
                            lager:debug("NOT enabling bypass logic for rocksdb", [])
                    end
            end
    end.

db_safe_access() ->
    case persistent_term:get({?MODULE, db_safe_access}, undefined) of
        Value when is_boolean(Value) ->
            Value;
        undefined ->
            {ok, SafeAccess} = aeu_env:find_config([<<"chain">>, <<"db_safe_access">>],
                                                   [user_config, schema_default, {value, false}]),
            lager:info("Safe DB-access mode is ~s", [if SafeAccess -> "ON"; true -> "OFF" end]),
            persistent_term:put({?MODULE, db_safe_access}, SafeAccess),
            SafeAccess
    end.

can_enable_direct_access() ->
    AllStandalone = all_standalone_tables(),
    case aeu_env:find_config([<<"chain">>, <<"db_direct_access">>], [ user_config
                                                                    , schema_default
                                                                    , {value, false} ]) of
        {ok, true} ->
            case AllStandalone of
                [] ->
                    lager:info("Enabling direct access for rocksdb", []),
                    true;
                [_|_] ->
                    lager:warning(
                      "NOT enabling direct access - Detected standalone tables. Migrate first", []),
                    false
            end;
        _ ->
            case AllStandalone of
                [] ->
                    lager:warning("Recommend enabling db_direct_access for best consistency protection", []);
                [_|_] ->
                    lager:warning("Recommend migrating db and enabling db_direct_access"
                                  " for best consistency protection", [])
            end,
            false
    end.

%% Initialization routines

check_db() ->
    try
        %% A node has lager from hook 102; eunit calls check_db/0 directly, and
        %% without logs a failure here is only a truncated erl_crash.dump.
        lager:start(),
        Mode = backend_mode(),
        SchemaExists = pre_existing_schema(Mode),
        lager:info("Database persist mode ~p", [maps:get(persist, Mode)]),
        lager:info("Database backend ~p", [maps:get(module, Mode)]),
        lager:info("Database directory ~s", [mnesia:system_info(directory)]),
        ok = application:ensure_started(mnesia),
        ok = assert_schema_node_name(Mode),
        initialize_db(Mode, SchemaExists)
    catch error:Reason:StackTrace ->
        error_logger:error_msg("CAUGHT error:~p / ~p~n", [Reason, StackTrace]),
        erlang:error(Reason)
    end.

start_db() ->
    lager:debug("starting db", []),
    load_database(),
    lager:debug("database loaded", []),
    aefa_fate_op:load_pre_iris_map_ordering(),
    %% Using a fully qualified call here to allow for mocking
    case aec_db:persisted_valid_genesis_block() of
        true ->
            aec_chain_state:ensure_chain_ends(),
            lager:debug("chain ends ensured", []),
            aec_chain_state:ensure_key_headers_height_store(),
            lager:debug("key headers height store ensured", []),
            ok;
        false ->
            lager:error("Persisted chain has a different genesis block than "
                        ++ "the one being expected. Aborting", []),
            error(inconsistent_database)
    end.

put_backend_module(#{module := M}) ->
    persistent_term:put(?PT_BACKEND_MODULE, M).

get_backend_module() ->
    persistent_term:get(?PT_BACKEND_MODULE).

mrdb_get_ref(Tab) ->
    mnesia_rocksdb_admin:get_ref(Tab, undefined).

%% Test interface
initialize_db(ram) ->
    initialize_db(expand_mode(ram), false).

%% == Test setup env
%% Ensures that e.g. persistent terms are present, logging which ones had to be added.

-ifdef(TEST).
install_test_env() ->
    ensure_backend_module(),
    aec_db_gc:install_test_env(),
    ok.

uninstall_test_env() ->
    aec_db_gc:cleanup(),
    remove_added_pts().

ensure_backend_module() ->
    Key = ?PT_BACKEND_MODULE,
    case persistent_term:get(Key, error) of
        error ->
            note_added_pt(Key),
            persistent_term:put(Key, get_test_backend_module());
        _ ->
            ok
    end.

get_test_backend_module() ->
    Str = os:getenv("AETERNITY_TESTCONFIG_DB_BACKEND", "mnesia"),
    list_to_existing_atom(Str).
note_added_pt(Key) ->
    Var = ?PT_ADDED_PTS,
    Set = persistent_term:get(Var, ordsets:new()),
    persistent_term:put(Var, ordsets:add_element(Key, Set)).

remove_added_pts() ->
    Keys = persistent_term:get(?PT_ADDED_PTS, ordsets:new()),
    [persistent_term:erase(K) || K <- Keys],
    persistent_term:erase(?PT_ADDED_PTS).
-endif.

%% == End Test setup env

initialize_db(Mode, SchemaExists) when is_boolean(SchemaExists) ->
    put_backend_module(Mode),
    add_backend_plugins(Mode),
    run_hooks('$aec_db_add_plugins', Mode),
    add_index_plugins(),
    run_hooks('$aec_db_add_index_plugins', Mode),
    ensure_mnesia_tables(Mode, SchemaExists),
    ok.

expand_mode(ram)  -> backend_mode(<<"mnesia">>, #{persist => false});
expand_mode(disc) -> disc_backend_mode();
expand_mode(M) when is_map(M) -> M.

run_hooks(Hook, Mode) ->
    [M:F(Mode) || {_App, {M,F}} <- setup:find_env_vars(Hook)].

fold_hooks(Hook, Acc0) ->
    lists:foldl(
      fun({_App, {M,F}}, Acc) ->
              M:F(Acc)
      end, Acc0, setup:find_env_vars(Hook)).

add_backend_plugins(#{module := Mod, alias := Alias}) when Mod =/= mnesia ->
    Mod:register(Alias);
add_backend_plugins(_) ->
    ok.

add_index_plugins() ->
    ok.

ensure_mnesia_tables(Mode, SchemaExists) when is_boolean(SchemaExists) ->
    Tables = tables(Mode),
    case SchemaExists of
        true ->
            CheckRes = check_mnesia_tables(Tables, []),
            lager:debug("CheckRes = ~p", [CheckRes]),
            maybe_wait_for_tabs(CheckRes),
            handle_table_errors(Tables, Mode, CheckRes);
        false ->
            [{atomic,ok} = mnesia:create_table(T, Spec) || {T, Spec} <- Tables],
            run_hooks('$aec_db_create_tables', Mode),
            ok
    end.

maybe_wait_for_tabs(Errors) ->
    case [T || {on_write_error_present, T} <- Errors] of
        [] -> ok;
        Tabs ->
            wait_for_tables(Tabs)
    end.

handle_table_errors(_Tables, _Mode, []) ->
    ok;
handle_table_errors(Tables, Mode, [{on_write_error_present, Table} | Tl]) ->
    remove_on_write_error(Table),
    handle_table_errors(Tables, Mode, Tl);
handle_table_errors(Tables, Mode, [{missing_table, aec_signal_count = Table} | Tl]) ->
    %% The table is new in node version 5.1.0.
    new_table_migration(Table, Tables),
    handle_table_errors(Tables, Mode, Tl);
handle_table_errors(Tables, Mode, [{missing_table, aec_peers = Table} | Tl]) ->
    %% The table is new in node version 5.6.0.
    new_table_migration(Table, Tables),
    handle_table_errors(Tables, Mode, Tl);
handle_table_errors(Tables, Mode, [{missing_table, aesc_state_cache_v2} | Tl]) ->
    aesc_db:create_tables(Mode),
    handle_table_errors(Tables, Mode, Tl);
handle_table_errors(Tables, Mode, [{missing_table, Table} | Tl] = Errors) ->
    case lists:keymember(Table, 1, Tables) of
        true ->
            new_table_migration(Table, Tables),
            handle_table_errors(Tables, Mode, Tl);
        false ->
            lager:error("Database check failed: ~p", [Errors]),
            erlang:error({table_check, Errors})
    end;
handle_table_errors(Tables, Mode, [{callback, {Mod, Fun, Args}} | Tl]) ->
    apply(Mod, Fun, Args),
    handle_table_errors(Tables, Mode, Tl);
handle_table_errors(_Tables, _Mode, Errors) ->
    lager:error("Database check failed: ~p", [Errors]),
    erlang:error({table_check, Errors}).

check_mnesia_tables([{Table, Spec}|Left], Acc) ->
    NewAcc = check_table(Table, Spec, Acc),
    check_mnesia_tables(Left, NewAcc);
check_mnesia_tables([], Acc) ->
    fold_hooks('$aec_db_check_tables', Acc).

check_table(Table, Spec, Acc) ->
    try
        UserProps = mnesia:table_info(Table, user_properties),
        UserPropsSpec = proplists:get_value(user_properties, Spec, []),
        Acc1 = check_table_vsn(Table, UserProps, UserPropsSpec, Acc),
        check_table_on_error(Table, UserProps, Acc1)
    catch
        _:_ ->
            [{missing_table, Table}|Acc]
    end.

check_table_vsn(Table, UserProps, UserPropsSpec, Acc) ->
    Vsn = proplists:get_value(vsn, UserProps),
    VsnSpec = proplists:get_value(vsn, UserPropsSpec),
    if
        Vsn =:= undefined ->
            [{missing_version, Table, UserProps}|Acc];
        VsnSpec =:= undefined ->
            lager:debug("missing vsn i Spec ~p", [UserPropsSpec]),
            [{missing_version_in_spec, Table, UserProps}|Acc];
        Vsn =:= VsnSpec ->
            Acc;
        true ->
            %% old version and spec are not equal
            {vsn, Old} = VsnSpec,
            {vsn, New} = Vsn,
            [{vsn_fail, Table, [{expected, New}, {got, Old}]}|Acc]
    end.

check_table_on_error(Table, UserProps, Acc) ->
    ROpts = proplists:get_value(rocksdb_opts, UserProps, []),
    case lists:keymember(on_write_error, 1, ROpts) orelse
         lists:keymember(on_write_error_store, 1, ROpts) of
        true ->
            [{on_write_error_present, Table}|Acc];
        false ->
            Acc
    end.

remove_on_write_error(Tab) ->
    lager:debug("will remove on_write settings on ~p", [Tab]),
    Res=
    mnesia_schema:schema_transaction(
      fun() ->
              case mnesia_schema:do_read_table_property(Tab, rocksdb_opts) of
                  undefined ->
                      skip;
                  {_, ROpts} ->
                      case lists:keydelete(
                             on_write_error, 1,
                             lists:keydelete(
                               on_write_error_store, 1, ROpts)) of
                          [] ->
                              mnesia_schema:do_delete_table_property(
                                Tab, rocksdb_opts);
                          ROpts1 ->
                              mnesia_schema:do_write_table_property(
                                Tab, {rocksdb_opts, ROpts1})
                      end
              end
      end),
    lager:debug("remove_on_write_error(~p) -> ~p", [Tab, Res]),
    Res.

assert_schema_node_name(#{persist := false}) ->
    ok;
assert_schema_node_name(#{persist := true}) ->
    [DbOwnerNode] = mnesia:table_info(schema, all_nodes),
    case DbOwnerNode =:= node() of
        true -> ok;
        false ->
            {ok,_DbDir} = aeu_env:find_config([<<"chain">>, <<"db_path">>],
                                              [user_config, schema_default]),
            error_logger:error_msg("Database cannot be loaded. "
                                   "It was created for the node ~p, and current node "
                                   "is ~p (these must not differ!).",
                        [DbOwnerNode, node()]),
            exit(wrong_db_owner_node)
    end.

pre_existing_schema(#{persist := false}) ->
    case disc_db_exists() of
        {true, Dir} ->
            lager:warning("Will not use existing Mnesia db (~s)", [Dir]),
            set_dummy_mnesia_dir(Dir);
        false ->
            ok
    end,
    false;
pre_existing_schema(#{persist := true}) ->
    case mnesia:create_schema([node()]) of
        {error, {_, {already_exists, _}}} -> true;
        ok -> false
    end.

disc_db_exists() ->
    Dir = default_dir(),
    case f_exists(Dir) of
        true ->
            {true, Dir};
        false ->
            false
    end.

f_exists(F) ->
    case file:read_link_info(F) of
        {ok, _} -> true;
        _ -> false
    end.

set_dummy_mnesia_dir(Dir) ->
    TS = erlang:system_time(millisecond),
    NewDir = find_nonexisting(filename:absname(Dir), TS),
    application:set_env(mnesia, dir, NewDir).

find_nonexisting(Dir, N) ->
    Path = Dir ++ "-" ++ integer_to_list(N),
    case f_exists(Path) of
        true ->
            find_nonexisting(Dir, N+1);
        false ->
            Path
    end.

default_dir() ->
    case application:get_env(mnesia, dir) of
        undefined ->
            %% This is is how mnesia produces the default. The result will
            %% be the same as long as the current working directory doesn't
            %% change between now and when mnesia starts.
            filename:absname(lists:concat(["Mnesia.", node()]));
        {ok, Dir} ->
            Dir
    end.

write_peer(Peer) ->
    PeerId = aec_peer:id(Peer),
    ?t(write(#aec_peers{key = PeerId, value = Peer})).

delete_peer(Peer) ->
    PeerId = aec_peer:id(Peer),
    ?t(delete(aec_peers, PeerId)).

%% to be used only in aec_sync:init to load persisted peeers
read_all_peers() ->
    Fun = fun(#aec_peers{value = Peer}, Acc) ->
              [Peer | Acc]
          end,
    ?t(foldl(Fun, [], aec_peers)).

new_table_migration(Table, Tables) ->
    {Table, Spec} = lists:keyfind(Table, 1, Tables),
    {atomic, ok} = mnesia:create_table(Table, Spec).
