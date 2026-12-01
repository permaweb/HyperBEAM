%%% @doc A device that inserts new messages into the schedule to allow processes
%%% to passively 'call' themselves without user interaction.
-module(dev_cron).
-export([once/3, every/3, stop/3, report/3, device_info/1]).
-include("include/hb.hrl").
-include_lib("eunit/include/eunit.hrl").

%% @doc Exported function for getting device info.
device_info(_) ->
    #{ default => fun handler/4, excludes => [<<"committers">>] }.

%% @doc Default handler: Assume that the key is an interval descriptor.
-spec handler(term(), #{ _ => _ }, #{ _ => _ }, map()) -> term().
handler(<<"set">>, Base, Req, Opts) ->
    hb_ao:raw(<<"message@1.0">>, <<"set">>, Base, Req, Opts);
handler(<<"keys">>, Base, _Req, _Opts) ->
    hb_ao:raw(<<"message@1.0">>, <<"keys">>, Base, #{}, #{});
handler(Interval, Base, Req, Opts) ->
    every(Base, Req#{ <<"interval">> => Interval }, Opts).

%% @doc Exported function for scheduling a one-time message.
-spec once(
    #{ _ => _ },
    #{ 'cron-path' => binary(), once => binary(), _ => _ },
    #{ _ => _ }
) -> {ok, #{ status := integer(), body := binary(), _ => _ }} | {error, _}.
once(_Base, Req, Opts) ->
    case extract_path(<<"once">>, Req, Opts) of
        not_found ->
            {error, <<"No cron path found in message.">>};
        CronPath ->
            ReqMsgID = hb_message:id(Req, all, Opts),
            % make the path specific for the end device to be used
            ModifiedReq =
                with_ip(
                    maps:remove(
                        <<"cron-path">>,
                        maps:put(<<"path">>, CronPath, Req)
                    ),
                    Opts
                ),
            % A task runs in one worker: a repeated request while it runs
            % answers with the same task.
            hb_name:singleton(
                {<<"cron@1.0">>, ReqMsgID},
                fun() -> once_worker(CronPath, ModifiedReq, Opts) end
            ),
            {
                ok,
                #{
                    <<"status">> => 200,
                    <<"cache-control">> => <<"no-store">>,
                    <<"body">> => ReqMsgID
                }
            }
    end.

%% @doc Internal function for scheduling a one-time message.
once_worker(Path, Req, Opts) ->
    % Resolve the singleton as `hb_http_server' resolves a request from the
    % wire: with the node's `request' and `response' hooks.
    try
        hb_http_server:resolve_request(
            Path,
            Req#{ <<"path">> => Path },
            hb_http_server:get_opts(Opts)
        )
    catch
        Class:Reason:Stacktrace ->
            ?event(
                cron_error,
                {cron_once_worker_error,
                    {path, Path},
                    {error, Class, Reason, {trace, Stacktrace}}
                }
            ),
            throw({error, Class, Reason, Stacktrace})
    end.

%% @doc Exported function for scheduling a recurring message.
-spec every(#{ _ => _ }, #{ interval := binary(), _ => _ }, #{ _ => _ }) ->
    {ok, #{ status := integer(), body := binary(), _ => _ }} | {error, _}.
every(_Base, Req, Opts) ->
    case {
        extract_path(Req, Opts),
        hb_ao:get(<<"interval">>, Req, Opts)
    } of
        {not_found, _} ->
            {error, <<"No cron path found in message.">>};
        {_, not_found} ->
            {error, <<"No interval found in message.">>};
        {CronPath, IntervalString} ->
            try
                IntervalMillis = parse_time(IntervalString),
                if IntervalMillis =< 0 ->
                    throw(invalid_interval_value);
                true ->
                    ok
                end,
                ReqMsgID = hb_message:id(Req, all, Opts),
                ModifiedReq =
                    with_ip(
                        hb_maps:without(
                            [
                                <<"interval">>,
                                <<"cron-path">>,
                                <<"every">>
                            ],
                            Req,
                            Opts
                        ),
                        Opts
                    ),
                % A task runs in one worker: a repeated request while it runs
                % answers with the same task.
                hb_name:singleton(
                    {<<"cron@1.0">>, ReqMsgID},
                    fun() ->
                        every_worker_loop(
                            CronPath,
                            ModifiedReq,
                            Opts,
                            IntervalMillis
                        )
                    end
                ),
                {
                    ok,
                    #{
                        <<"status">> => 200,
                        <<"cache-control">> => <<"no-store">>,
                        <<"body">> => ReqMsgID
                    }
                }
            catch
                _:{invalid_time_unit, Unit} ->
                    {error, <<"Invalid time unit: ", Unit/binary>>};
                _:invalid_interval_value ->
                    {error, <<"Invalid interval value.">>};
                _:Reason:_Stack ->
                    {error, {<<"Error parsing interval">>, Reason}}
            end
    end.

%% @doc Exported function for stopping a scheduled task.
-spec stop(#{ _ => _ }, #{ stop := binary(), _ => _ }, #{ _ => _ }) ->
    {ok, #{ status := integer(), body := _, _ => _ }} | {error, _}.
stop(_Base, Req, Opts) ->
    case hb_maps:get(<<"stop">>, Req, not_found, Opts) of
        not_found ->
            {error, <<"No task ID found in message.">>};
        TaskID ->
            Name = {<<"cron@1.0">>, TaskID},
            case hb_name:lookup(Name) of
                Pid when is_pid(Pid) ->
                    ?event({cron_stopping_task, {task_id, TaskID}, {pid, Pid}}),
                    exit(Pid, kill),
                    hb_name:unregister(Name),
                    {ok, #{
                        <<"status">> => 200,
                        <<"cache-control">> => <<"no-store">>,
                        <<"body">> => #{
                            <<"message">> => <<"Task stopped successfully">>,
                            <<"task-id">> => TaskID
                        }
                    }};
                undefined ->
                    {error, <<"Task not found.">>};
                Error ->
                    ?event(
                        {cron_stop_lookup_error,
                            {task_id, TaskID},
                            {error, Error}
                        }
                    ),
                    {error, #{
                        <<"error">> =>
                            <<"Failed to lookup task or unexpected result">>,
                        <<"details">> => Error
                    }}
            end
    end.

%% @doc Exported function for getting a scheduled task status report.
-spec report(#{ _ => _ }, #{ report := binary(), _ => _ }, #{ _ => _ }) ->
    {ok, #{ 'task-id' := binary(), active := boolean(), _ => _ }} | {error, _}.
report(_Base, Req, Opts) ->
    case hb_maps:get(<<"report">>, Req, not_found, Opts) of
        not_found ->
            {error, <<"No task ID found in message.">>};
        TaskID ->
            Name = {<<"cron@1.0">>, TaskID},
            Active =
                case hb_name:lookup(Name) of
                    Pid when is_pid(Pid) -> erlang:is_process_alive(Pid);
                    undefined -> false
                end,
            {ok, #{
                <<"status">> => 200,
                <<"cache-control">> => <<"no-store">>,
                <<"task-id">> => TaskID,
                <<"active">> => Active
            }}
    end.

every_worker_loop(CronPath, Req, Opts, IntervalMillis) ->
    Req1 = Req#{<<"path">> => CronPath},
    ?event(
        {cron_every_worker_executing,
            {path, CronPath},
            {req_id, hb_message:id(Req, all, Opts)}
        }
    ),
    try
        hb_http_server:resolve_request(
            CronPath,
            Req1,
            hb_http_server:get_opts(Opts)
        ),
        ?event({cron_every_worker_executed, {path, CronPath}})
    catch
        Class:Reason:Stack ->
            ?event(
                cron_error,
                {cron_every_worker_error,
                    {path, CronPath},
                    {error, Class, Reason, {trace, Stack}}
                }
            )
    end,
    timer:sleep(IntervalMillis),
    every_worker_loop(CronPath, Req, Opts, IntervalMillis).

%% @doc Parse a time string into milliseconds.
parse_time(BinString) ->
    [AmountStr, UnitStr] = binary:split(BinString, <<"-">>),
    Amount = binary_to_integer(AmountStr),
    Unit = string:lowercase(binary_to_list(UnitStr)),
    case Unit of
        "millisecond" ++ _ -> Amount;
        "second" ++ _ -> Amount * 1000;
        "minute" ++ _ -> Amount * 60 * 1000;
        "hour" ++ _ -> Amount * 60 * 60 * 1000;
        "day" ++ _ -> Amount * 24 * 60 * 60 * 1000;
        _ -> throw({invalid_time_unit, UnitStr})
    end.

%% @doc Give the request of a task the private `ip' `cron@1.0' if it has none.
%% The node's request hooks identify a caller by its `ip' (`rate-limit@1.0'
%% keeps a balance for each), so the executions of a task that the node
%% registers itself are counted together, and apart from other requests that
%% have no `ip', such as those relayed by `tunnel@1.0'. A task that a client
%% registers keeps the client's `ip'.
with_ip(Req, Opts) ->
    case hb_private:get(<<"ip">>, Req, Opts) of
        not_found -> hb_private:set(Req, <<"ip">>, <<"cron@1.0">>, Opts);
        _ -> Req
    end.

%% @doc Extract the path from the request message, given the name of the key
%% that was invoked.
extract_path(Req, Opts) ->
    extract_path(hb_maps:get(<<"path">>, Req, Opts), Req, Opts).
extract_path(Key, Req, Opts) ->
    hb_ao:get_first([{Req, Key}, {Req, <<"cron-path">>}], Opts).

%%% Tests

stop_once_test() ->
    % Start a new node
    Node = hb_http_server:start_node(),
    % Set up a standard test worker (even though delay doesn't use its state)
    TestWorkerPid = spawn(fun test_worker/0),
    TestWorkerNameId = hb_util:human_id(crypto:strong_rand_bytes(32)),
    hb_name:register({<<"test">>, TestWorkerNameId}, TestWorkerPid),
    % Create a "once" task targeting the delay function
    OnceUrlPath =
        <<
            "/~cron@1.0/once?test-id=", TestWorkerNameId/binary,
            "&cron-path=/~test-device@1.0/delay"
        >>,
    {ok, #{ <<"body">> := OnceTaskID }} = hb_http:get(Node, OnceUrlPath, #{}),
    ?event({cron_stop_once_test_created, {task_id, OnceTaskID}}),
    % Give a short delay to ensure the task has started and called handle,
    % entering the sleep
    timer:sleep(200),
    % Verify the once task worker process is registered and alive
    OncePid = hb_name:lookup({<<"cron@1.0">>, OnceTaskID}),
    ?assert(is_pid(OncePid), "Lookup did not return a PID"),
    ?assert(
        erlang:is_process_alive(OncePid),
        "OnceWorker process died prematurely"
    ),
    % Call stop on the once task while it's sleeping
    OnceStopPath = <<"/~cron@1.0/stop=", OnceTaskID/binary>>,
    {ok, OnceStopResult} = hb_http:get(Node, OnceStopPath, #{}),
    ?event({cron_stop_once_test_stopped, OnceStopResult}),
    % Verify success response from stop
    ?assertMatch(#{<<"status">> := 200}, OnceStopResult),
    % Verify name is unregistered
    ?assertEqual(undefined, hb_name:lookup({<<"cron@1.0">>, OnceTaskID})),
    % Allow a moment for the kill signal to be processed
    timer:sleep(100),
    % Verify process termination
    ?assertNot(erlang:is_process_alive(OncePid), "Process not killed by stop"),
    % Call stop again to verify 404 response
    {error, <<"Task not found.">>} = hb_http:get(Node, OnceStopPath, #{}).

%% @doc This test verifies that a recurring task can be stopped by
%% calling the stop function with the task ID.
stop_every_test() ->
    % Start a new node
    Node = hb_http_server:start_node(),
    % Set up a test worker process to hold state (counter)
    TestWorkerPid = spawn(fun test_worker/0),
    TestWorkerNameId = hb_util:human_id(crypto:strong_rand_bytes(32)),
    hb_name:register({<<"test">>, TestWorkerNameId}, TestWorkerPid),
    % Create an "every" task that calls the test worker
    EveryUrlPath =
        <<
            "/~cron@1.0/every?test-id=", TestWorkerNameId/binary,
            "&interval=200-milliseconds",
            "&cron-path=/~test-device@1.0/increment_counter"
        >>,
    {ok, #{ <<"body">> := CronTaskID }} = hb_http:get(Node, EveryUrlPath, #{}),
    % A repeated request answers with the same task and starts no worker.
    {ok, #{ <<"body">> := CronTaskID }} = hb_http:get(Node, EveryUrlPath, #{}),
    ?event({cron_stop_every_test_created, CronTaskID}),
    % Verify the cron worker process was registered and is alive
    CronWorkerPid = hb_name:lookup({<<"cron@1.0">>, CronTaskID}),
    ?assert(is_pid(CronWorkerPid)),
    ?assert(erlang:is_process_alive(CronWorkerPid)),
    % Wait a bit to ensure the cron worker has run a few times
    timer:sleep(400),
    % Call stop on the cron task using its ID
    EveryStopPath = <<"/~cron@1.0/stop=", CronTaskID/binary>>,
    {ok, EveryStopResult} = hb_http:get(Node, EveryStopPath, #{}),
    ?event({cron_stop_every_test_stopped, EveryStopResult}),
    % Verify success response
    ?assertMatch(#{<<"status">> := 200}, EveryStopResult),
    % Verify the cron task name is unregistered (lookup returns undefined)
    ?assertEqual(undefined, hb_name:lookup({<<"cron@1.0">>, CronTaskID})),
    % Allow a moment for the process termination signal to be processed
    timer:sleep(100),
    % Verify the cron worker process is terminated
    ?assertNot(erlang:is_process_alive(CronWorkerPid)),
    % Check the counter in the original test worker was incremented
    TestWorkerPid ! {get, self()},
    receive
        {state, State = #{count := Count}} ->
            ?event({cron_stop_every_test_counter_state, State}),
            ?assert(Count > 0)
    after 1000 ->
        throw(no_response_from_worker)
    end,
    % No worker of the task is left: the counter stays where the stop left it.
    TestWorkerPid ! {get, self()},
    receive {state, Stopped} -> ok end,
    timer:sleep(400),
    TestWorkerPid ! {get, self()},
    receive {state, Later} -> ?assertEqual(Stopped, Later) end,
    % Call stop again using the same CronTaskID to verify the error
    {error, <<"Task not found.">>} = hb_http:get(Node, EveryStopPath, #{}).

report_every_test() ->
    Node = hb_http_server:start_node(),
    TestWorkerPid = spawn(fun test_worker/0),
    TestWorkerNameId = hb_util:human_id(crypto:strong_rand_bytes(32)),
    hb_name:register({<<"test">>, TestWorkerNameId}, TestWorkerPid),
    EveryUrlPath =
        <<
            "/~cron@1.0/every?test-id=", TestWorkerNameId/binary,
            "&interval=200-milliseconds",
            "&every=/~test-device@1.0/update_state"
        >>,
    {ok, #{ <<"body">> := CronTaskID }} = hb_http:get(Node, EveryUrlPath, #{}),
    ReportPath = <<"/~cron@1.0/report=", CronTaskID/binary>>,
    ?assertMatch(
        {ok, #{<<"task-id">> := CronTaskID, <<"active">> := true}},
        hb_http:get(Node, ReportPath, #{})
    ),
    % The request of each execution does not contain `every'.
    timer:sleep(400),
    TestWorkerPid ! {get, self()},
    receive {state, State} -> ?assertNot(maps:is_key(<<"every">>, State)) end,
    EveryStopPath = <<"/~cron@1.0/stop=", CronTaskID/binary>>,
    % The stop reply contains the task's ID under `task-id', as the report does.
    ?assertMatch(
        {ok, #{<<"body">> := #{<<"task-id">> := CronTaskID}}},
        hb_http:get(Node, EveryStopPath, #{})
    ),
    ?assertMatch(
        {ok, #{<<"task-id">> := CronTaskID, <<"active">> := false}},
        hb_http:get(Node, ReportPath, #{})
    ).

%% @doc This test verifies that a one-time task can be scheduled and executed.
once_executed_test() ->
    % start a new node
    Node = hb_http_server:start_node(),
    % spawn a worker on the new node that calls test_worker/0 which inits
    % test_worker/1 with a state of undefined
    PID = spawn(fun test_worker/0),
    % generate a random id that we can then use later to lookup the worker
    ID = hb_util:human_id(crypto:strong_rand_bytes(32)),
    % register the worker with the id
    hb_name:register({<<"test">>, ID}, PID),
    % Construct the URL path with the dynamic ID
    UrlPath =
        <<
            "/~cron@1.0/once=\"/~test-device@1.0/update_state\"",
            "?test-id=",
            ID/binary
        >>,
    % this should call the worker via the test device
    % the test device should look up the worker via the id given
    {ok, #{ <<"body">> := _ReqMsgId }} = hb_http:get(Node, UrlPath, #{}),
    % wait for the request to be processed
    timer:sleep(400),
    % send a message to the worker to get the state
    PID ! {get, self()},
    % receive the state from the worker
    receive
        {state, State} ->
            ?event({once_executed_test_received_state, State}),
            ?assertMatch(#{ <<"test-id">> := ID }, State),
            % The execution is a request for its own path, as from the wire.
            ?assertEqual(
                <<"/~test-device@1.0/update_state">>,
                hb_private:get(<<"http-request/path">>, State, #{})
            )
    after 1000 ->
        FinalLookup = hb_name:lookup({<<"test">>, ID}),
        ?event(
            {timeout_waiting_for_worker,
                {pid, PID},
                {lookup_result, FinalLookup}
            }
        ),
        throw(no_response_from_worker)
    end.

%% @doc This test verifies that a recurring task can be scheduled and executed.
every_worker_loop_test() ->
    Node = hb_http_server:start_node(),
    PID = spawn(fun test_worker/0),
    ID = hb_util:human_id(crypto:strong_rand_bytes(32)),
    hb_name:register({<<"test">>, ID}, PID),
    UrlPath =
        <<
            "/~cron@1.0/200-milliseconds",
            "=\"/~test-device@1.0/increment_counter\"",
            "?test-id=",
            ID/binary
        >>,
    ?event({cron_every_test_send_url, UrlPath}),
    {ok, #{ <<"body">> := ReqMsgId }} = hb_http:get(Node, UrlPath, #{}),
    ?event({cron_every_test_get_done, {req_id, ReqMsgId}}),
    timer:sleep(700),
    PID ! {get, self()},
    % receive the state from the worker
    receive
        {state, State = #{count := C}} ->
            ?event({cron_every_test_received_state, State}),
            ?assert(C >= 3)
    after 1000 ->
        FinalLookup = hb_name:lookup({<<"test">>, ID}),
        ?event(
            {cron_every_test_timeout,
                {pid, PID},
                {lookup_result, FinalLookup}
            }
        ),
        throw({test_timeout_waiting_for_state, {id, ID}})
    end.

%% @doc A task's executions carry the address of the client whose request
%% registered the task. A task that the node registers itself has no client,
%% and its executions carry the address `cron@1.0'.
tick_ip_test() ->
    Wallet = ar_wallet:new(),
    Node = hb_http_server:start_node(#{ <<"priv-wallet">> => Wallet }),
    Opts =
        hb_http_server:get_opts(
            #{
                <<"http-server">> =>
                    hb_util:human_id(ar_wallet:to_address(Wallet))
            }
        ),
    % A task that the node registers, through AO-Core.
    Internal = spawn(fun test_worker/0),
    InternalID = hb_util:human_id(crypto:strong_rand_bytes(32)),
    hb_name:register({<<"test">>, InternalID}, Internal),
    {ok, #{ <<"body">> := InternalTask }} =
        hb_ao:resolve(
            #{ <<"device">> => <<"cron@1.0">> },
            #{
                <<"path">> => <<"every">>,
                <<"interval">> => <<"100-milliseconds">>,
                <<"cron-path">> => <<"/~test-device@1.0/update_state">>,
                <<"test-id">> => InternalID
            },
            Opts
        ),
    % A task that a client registers, over HTTP.
    Client = spawn(fun test_worker/0),
    ClientID = hb_util:human_id(crypto:strong_rand_bytes(32)),
    hb_name:register({<<"test">>, ClientID}, Client),
    {ok, #{ <<"body">> := ClientTask }} =
        hb_http:get(
            Node,
            <<
                "/~cron@1.0/every?test-id=", ClientID/binary,
                "&interval=100-milliseconds",
                "&cron-path=/~test-device@1.0/update_state"
            >>,
            #{}
        ),
    timer:sleep(500),
    ?assertEqual(
        <<"cron@1.0">>,
        hb_private:get(<<"ip">>, worker_state(Internal), Opts)
    ),
    ?assertEqual(
        <<"127.0.0.1">>,
        hb_private:get(<<"ip">>, worker_state(Client), Opts)
    ),
    stop_tasks([InternalTask, ClientTask], Opts).

%% @doc The executions of tasks that the node registers itself are counted by
%% `rate-limit@1.0' apart from other requests without a client address. Once
%% they have used up their balance, a request through `tunnel@1.0', which has
%% no client address either, is still served.
tick_rate_limit_test() ->
    % A broker that relays requests to the origin, and an origin that serves
    % each caller 19 requests, with no recharge during the test.
    Broker =
        hb_http_server:start_node(
            #{
                <<"on">> =>
                    #{
                        <<"request">> =>
                            #{
                                <<"device">> => <<"tunnel@1.0">>,
                                <<"path">> => <<"request">>
                            }
                    }
            }
        ),
    Wallet = ar_wallet:new(),
    Origin = hb_util:human_id(ar_wallet:to_address(Wallet)),
    hb_http_server:start_node(
        #{
            <<"priv-wallet">> => Wallet,
            <<"rate-limit-max">> => 20,
            <<"rate-limit-requests">> => 1,
            <<"rate-limit-period">> => 3600,
            <<"on">> =>
                #{
                    <<"request">> =>
                        #{ <<"device">> => <<"rate-limit@1.0">> }
                }
        }
    ),
    Opts = hb_http_server:get_opts(#{ <<"http-server">> => Origin }),
    {ok, _} =
        hb_ao:resolve(
            #{ <<"device">> => <<"tunnel@1.0">> },
            #{ <<"path">> => <<"connect">>, <<"peer">> => Broker },
            Opts
        ),
    % Four tasks that the node registers, each executing every 20 ms.
    Worker = spawn(fun test_worker/0),
    ID = hb_util:human_id(crypto:strong_rand_bytes(32)),
    hb_name:register({<<"test">>, ID}, Worker),
    Tasks =
        lists:map(
            fun(N) ->
                {ok, #{ <<"body">> := Task }} =
                    hb_ao:resolve(
                        #{ <<"device">> => <<"cron@1.0">> },
                        #{
                            <<"path">> => <<"every">>,
                            <<"interval">> => <<"20-milliseconds">>,
                            <<"cron-path">> =>
                                <<"/~test-device@1.0/increment_counter">>,
                            <<"test-id">> => ID,
                            <<"task">> => N
                        },
                        Opts
                    ),
                Task
            end,
            lists:seq(1, 4)
        ),
    % About 200 executions in a second: the limiter refuses all but 19.
    timer:sleep(1_000),
    #{ count := Count } = worker_state(Worker),
    ?assert(Count > 0),
    ?assert(Count =< 20),
    % A request through the tunnel arrives at the origin without a client
    % address.
    ?assertMatch(
        {ok, _},
        hb_http:get(
            Broker,
            <<"/~meta@1.0/info/address?tunnel-target=", Origin/binary>>,
            #{}
        )
    ),
    stop_tasks(Tasks, Opts),
    hb_ao:resolve(
        #{ <<"device">> => <<"tunnel@1.0">> },
        #{
            <<"path">> => <<"connect">>,
            <<"peer">> => Broker,
            <<"workers">> => 0
        },
        Opts
    ).

%% @doc Stop each of the given tasks.
stop_tasks(Tasks, Opts) ->
    lists:foreach(
        fun(Task) ->
            {ok, _} =
                hb_ao:resolve(
                    #{ <<"device">> => <<"cron@1.0">> },
                    #{ <<"path">> => <<"stop">>, <<"stop">> => Task },
                    Opts
                )
        end,
        Tasks
    ).

%% @doc Return the state of a test worker.
worker_state(Worker) ->
    Worker ! {get, self()},
    receive {state, State} -> State
    after 1000 -> throw(no_response_from_worker)
    end.

%% @doc This is a helper function that is used to test the cron device.
%% It is used to increment a counter and update the state of the worker.
test_worker() -> test_worker(#{count => 0}).
test_worker(State) ->
    receive
        {increment} ->
            NewCount = maps:get(count, State, 0) + 1,
            ?event({test_worker_incremented, NewCount}),
            test_worker(State#{count := NewCount});
        {update, NewState} ->
            ?event({test_worker_updated, NewState}),
            test_worker(NewState);
        {get, Pid} ->
            Pid ! {state, State},
            test_worker(State)
    end.
