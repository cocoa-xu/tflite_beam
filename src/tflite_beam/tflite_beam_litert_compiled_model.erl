%% @doc
%% LiteRT's compiled model, as it is.
%%
%% This is not the faster way to run a model. Measured on one machine against
%% `mobilenet_v2_1.0_224', a compiled model on the GPU and an interpreter with
%% the same plugin attached through `tflite_beam_delegate:external/2' land in
%% the same band, because underneath they are the same delegate. Reach for this
%% when you want to see **where the time went**: a profiler can be attached to a
%% compiled model and to nothing else, and it reports every operator, how long
%% it took, and whether an accelerator or the CPU ran it.
%%
%% A model owns its input and output buffers, allocated once when it is built,
%% so `run/2' writes into those buffers, runs, and reads back out of them. LiteRT
%% does not promise its compiled model API is safe to enter from two threads, so
%% a second caller arriving while one is inside the model is **refused** with
%% `{error, <<"compiled model is in use by another caller">>}' rather than
%% admitted. That is a refusal, not a queue: callers who would rather wait their
%% turn want `tflite_beam_litert_compiled_model_server'.
-module(tflite_beam_litert_compiled_model).

-include_lib("kernel/include/file.hrl").

-export([
    environment/0, environment/1,
    signatures/2,
    new/2, new/3, backend_options/1,
    run/2,
    fully_accelerated/1, non_cpu_fully_accelerated/1,
    last_inference_duration/1, delegation_metrics/1,
    io_sizes/1,
    profile/1, profile/2,
    pending_events/1,
    available/0,
    reset_profile/1,
    summarise_profile/1,
    run_with_metrics/2, run_with_metrics/3,
    controlling_process/1, controlling_process/2,
    platform_support/0,
    runtime_abi_version/0
]).

-type accelerator() :: cpu | gpu | npu.
-type precision() :: default | fp16 | fp32 | fp16_with_fp32_accum.
%% The signature index crosses into the NIF through enif_get_int, so the range
%% is the C int range and not every non_neg_integer().
-type signature_index() :: 0..2147483647.
%% Same range and for the same reason: it crosses into the NIF as a C int.
-type detail_level() :: 0..2147483647.
%% How many recent events profile/2 answers with, zero meaning all of them.
-type event_limit() :: 0..2147483647.
-type operator_kind() :: operator | delegate_operator | delegate_profiled.
%% What a profiling event is. An integer means this build met a type LiteRT has
%% since added, which is reported rather than dropped.
-type event_type() :: default | operator_kind()
                    | runtime_instrumentation | telemetry
                    | telemetry_report_settings | telemetry_delegate
                    | telemetry_delegate_report_settings | integer().
-type event_source() :: litert | tflite_interpreter | tflite_delegate | integer().
-type event() :: #{tag := binary(), us := non_neg_integer(),
                   type := event_type(), source := event_source()}.
-type summary_entry() :: #{tag := binary(), kind := operator_kind(),
                           count := pos_integer(), us := non_neg_integer()}.
%% Whatever the accelerator chose to report. `unsupported' is a value of a kind
%% LiteRtAny can hold but this library has no term for.
-type metric_value() :: integer() | float() | boolean() | binary() | unsupported.
-type metrics_options() :: #{
    detail_level => detail_level(),
    host_timing => boolean(),
    extra_metrics => [{binary(), integer() | float() | boolean() | binary()}]
}.
-type opts() :: #{
    backend_options => backend_options(),
    accelerators => [accelerator()],
    precision => precision(),
    profile => boolean(),
    signature => signature_index() | binary() | string(),
    max_model_bytes => non_neg_integer()
}.
-type hardware_type() :: accelerator() | integer().
-type accelerator_delegation_metrics() :: #{
    name := binary(),
    hardware_types := [hardware_type()],
    delegated_node_count := non_neg_integer(),
    partition_count := non_neg_integer()
}.
-type delegation_metrics() :: #{
    total_node_count := non_neg_integer(),
    accelerators := [accelerator_delegation_metrics()]
}.
-type backend_options() :: #{
    cpu => map(), gpu => map(), apple_coreai => map(), arm => map(), arm_vulkan_ml => map(),
    compiler => map(), runtime => map(), samsung => map(), webnn => map(),
    intel_openvino => map(), google_tensor => map(), mediatek => map(), qualcomm => map()
}.
-export_type([accelerator/0, hardware_type/0, precision/0, opts/0, signature_index/0, event_limit/0,
              detail_level/0, operator_kind/0, event/0, event_type/0,
              event_source/0, summary_entry/0, metric_value/0, metrics_options/0,
              accelerator_delegation_metrics/0, delegation_metrics/0, backend_options/0]).

%% @doc
%% What this build of the library can reach.
%%
%% Compile-time answers, decided by LiteRT from the macros it was built with and
%% by what this build turns off. `opencl' reads false everywhere here, because
%% this library defines `LITERT_DISABLE_OPENCL_SUPPORT': LiteRT's own OpenCL
%% layer exists so it can pass CL buffers around itself and nothing here asks it
%% to, while a GPU accelerator plugin brings its own OpenCL and is unaffected.
%% This says "was it compiled in", not "is a device present"; the second
%% question is answered by asking for the accelerator and being refused.
-spec platform_support() -> {ok, #{atom() => boolean()}} | {error, binary()}.
platform_support() ->
    case tflite_beam_nif:litert_platform_support() of
        Map when is_map(Map) -> {ok, Map};
        Error -> Error
    end.

%% @doc The LiteRT runtime C API ABI version string (e.g. `<<"1.7.0">>').
-spec runtime_abi_version() -> {ok, binary()} | {error, binary()}.
runtime_abi_version() ->
    tflite_beam_nif:litert_runtime_abi_version().

%% @doc
%% Whether this build has the LiteRT API at all.
%%
%% It is a build option and it is off by default, so every other function in
%% this module answers `{error, <<"the LiteRT API was not compiled...">>}' on an
%% ordinary build. This is the cheap way to ask first rather than to find out
%% from a call that was supposed to do something.
-spec available() -> boolean().
available() ->
    case platform_support() of
        {ok, _} -> true;
        _ -> false
    end.

%% @doc
%% An environment with no directory to look for accelerator plugins in.
%%
%% Not a guarantee that none is found: LiteRT still passes a bare filename to
%% the platform loader, which has its own search paths. It is the way to say
%% "I am not pointing you at one", not the way to say "there is none".
-spec environment() -> {ok, reference()} | {error, binary()}.
environment() ->
    environment(<<>>).

%% @doc
%% An environment that looks for accelerator plugins in `Dir'.
%%
%% A GPU accelerator is a shared library loaded at run time, and LiteRT looks
%% for it by filename relative to this directory. Leave it empty and the search
%% happens relative to nothing, so a GPU compile falls back to the CPU with
%% only a line in the log to say why.
-spec environment(binary() | string()) -> {ok, reference()} | {error, binary()}.
environment(Dir) when is_list(Dir) ->
    case to_binary(Dir) of
        {ok, Binary} -> environment(Binary);
        Error -> Error
    end;
environment(Dir) when is_binary(Dir) ->
    case check_no_nul(Dir, <<"runtime library directory">>) of
        ok -> tflite_beam_nif:litert_environment_new(Dir);
        Error -> Error
    end.

%% @doc
%% The signature keys of a model, in index order.
%%
%% A model with no named signatures still has one, and it comes back as the
%% empty key. Reading these needs the model but not a compile, so it is the
%% cheap way to find out what `new/3' can be asked for.
-spec signatures(reference(), binary() | string()) -> {ok, [binary()]} | {error, binary()}.
signatures(Env, Path) when is_list(Path) ->
    case to_binary(Path) of
        {ok, Binary} -> signatures(Env, Binary);
        Error -> Error
    end;
signatures(Env, Path) when is_binary(Path) ->
    case check_no_nul(Path, <<"model path">>) of
        ok -> tflite_beam_nif:litert_model_signatures(Env, Path);
        Error -> Error
    end.

%% @doc A compiled model on the CPU, with no profiling.
-spec new(reference(), binary() | string()) -> {ok, reference()} | {error, binary()}.
new(Env, Path) ->
    new(Env, Path, #{}).

%% @doc
%% Compile `Path' in `Env'.
%%
%% ==== Keyword Parameters ====
%% @param accelerators Which hardware may run the model, as a list. The default
%% is `[cpu]'. Naming `gpu' does not promise a GPU: if no accelerator plugin is
%% found the compile fails rather than quietly running on the CPU, so check the
%% result rather than assuming.
%% @param precision What a GPU accelerator should compute in.
%% @param backend_options Typed settings for CPU, GPU and vendor plugins.
%% They are validated by LiteRT and merged with `precision' before compilation.
%% A setting takes effect only when the loaded backend supports it.
%%
%% `default' asks for nothing and lets the accelerator decide, which is not the
%% same as asking for `fp32'. Measured against the plugins in
%% `tflite_delegate_plugins', `default' does come out as float32, because those
%% pass the delegate's own default and TFLite's GPU delegates keep float32; a
%% different accelerator may well choose float16 when it can. Name `fp32' if
%% the accuracy matters rather than relying on the default to mean it.
%%
%% `fp32' agrees with the CPU answer to within rounding. `fp16' is faster and
%% does not; on an M4 Max the largest element-wise difference against the CPU
%% went from 3.02e-6 to 2.01e-2. `fp16_with_fp32_accum' asks for float16
%% arithmetic accumulated in float32 where the backend offers it. All of them
%% are ignored by the CPU.
%% @param signature Which signature this model runs, as an index or a key. The
%% buffers are allocated for that one signature and `run/2' runs it, so a model
%% with several signatures needs one of these per signature rather than one that
%% switches. Defaults to the first.
%% @param max_model_bytes Refuse a model file larger than this, before LiteRT
%% reads and parses it. Zero, the default, means no ceiling. Worth setting when
%% the path comes from somewhere you do not control, because what LiteRT
%% allocates for a model is invisible to the emulator's memory accounting.
%% @param profile Whether to record per-operator timings, readable with
%% `profile/1'. Measured on `mobilenet_v2_1.0_224', 50 runs, three times each:
%% at most 1.05x on the CPU and nothing measurable on the GPU, where the whole
%% graph is one delegate node and there is no per-operator boundary left to
%% time. That is one model on one machine and not a promise; a graph the
%% accelerator splits into many nodes has many more boundaries to time.
%% The events accumulate across runs, so `reset_profile/1' is what keeps a
%% long-lived model bounded.
-spec new(reference(), binary() | string(), opts()) -> {ok, reference()} | {error, binary()}.
new(Env, Path, Opts) when is_list(Path) ->
    case to_binary(Path) of
        {ok, Binary} -> new(Env, Binary, Opts);
        Error -> Error
    end;
new(Env, Path, Opts) when is_binary(Path), is_map(Opts) ->
    case check_no_nul(Path, <<"model path">>) of
        ok -> new_checked(Env, Path, Opts);
        Error -> Error
    end.

%% Every option value is checked here rather than left to a guard, because a
%% wrong value in an options map is an ordinary mistake and the caller of a
%% function whose siblings all answer {error, Binary} should not have to catch
%% one of them instead.
new_checked(Env, Path, Opts) ->
    case check_model_size(Path, maps:get(max_model_bytes, Opts, 0)) of
        ok -> new_validated(Env, Path, Opts);
        Error -> Error
    end.

%% A model file is read and parsed by LiteRT before anything here can object, and
%% the memory that takes is invisible to the emulator's accounting. A caller that
%% takes model paths from somewhere it does not control wants a ceiling; one that
%% ships its own models does not, so the default is none.
check_model_size(_Path, 0) ->
    ok;
check_model_size(Path, Max) when is_integer(Max), Max > 0 ->
    case file:read_file_info(Path) of
        {ok, #file_info{size = Size}} when Size > Max ->
            {error, iolist_to_binary(
                io_lib:format("the model is ~p bytes and the limit is ~p", [Size, Max]))};
        {ok, _} ->
            ok;
        {error, Reason} ->
            {error, iolist_to_binary(
                io_lib:format("cannot read ~ts: ~p", [Path, Reason]))}
    end;
check_model_size(_Path, Other) ->
    {error, iolist_to_binary(
        io_lib:format("max_model_bytes must be a non-negative integer, got ~p", [Other]))}.

new_validated(Env, Path, Opts) ->
    with_result([
        fun() -> accelerator_set(maps:get(accelerators, Opts, [cpu])) end,
        fun() -> precision_value(maps:get(precision, Opts, default)) end,
        fun() -> profile_flag(maps:get(profile, Opts, false)) end
    ], fun([Accel, Prec, Profile]) ->
        new_with_signature(Env, Path, Accel, Prec, Profile, Opts)
    end).

%% Runs each check, stops at the first {error, _}, and hands the values on.
with_result(Checks, Continue) ->
    with_result(Checks, [], Continue).

with_result([], Acc, Continue) ->
    Continue(lists:reverse(Acc));
with_result([Check | Rest], Acc, Continue) ->
    case Check() of
        {ok, Value} -> with_result(Rest, [Value | Acc], Continue);
        {error, _} = Error -> Error
    end.

profile_flag(true) -> {ok, 1};
profile_flag(false) -> {ok, 0};
profile_flag(Other) ->
    {error, iolist_to_binary(
        io_lib:format("profile must be true or false, got ~p", [Other]))}.

%% @doc Validate backend settings with LiteRT and return their serialized payloads.
%% This checks configuration without loading a model or requiring vendor hardware.
-spec backend_options(backend_options()) -> {ok, [{binary(), binary()}]} | {error, binary()}.
backend_options(Options) ->
    tflite_beam_nif:litert_backend_options(Options).

new_with_signature(Env, Path, Accel, Prec, Profile, Opts) ->
    case signature_index(Env, Path, maps:get(signature, Opts, 0)) of
        {ok, Index} ->
            case maps:find(backend_options, Opts) of
                error -> tflite_beam_nif:litert_compiled_model_new(Env, Path, Accel, Prec, Profile, Index);
                {ok, Backend} ->
                    tflite_beam_nif:litert_compiled_model_new(Env, Path, Accel, Prec, Profile, Index, Backend)
            end;
        Error ->
            Error
    end.

%% @doc
%% Run the model over `Inputs' and return its outputs.
%%
%% One binary per input, each exactly the size `io_sizes/1' reports; anything
%% else is refused rather than truncated or padded.
-spec run(reference(), [binary()]) -> {ok, [binary()]} | {error, binary()}.
run(Model, Inputs) when is_list(Inputs) ->
    tflite_beam_nif:litert_compiled_model_run(Model, Inputs).

%% @doc
%% Whether anything is left for the ordinary interpreter to run.
%%
%% True means no undelegated operations remain, which several accelerators
%% between them can satisfy just as well as one. False does not have to mean a
%% split between accelerators either: it means at least one operation is running
%% the ordinary way. `profile/1' is what says which.
-spec fully_accelerated(reference()) -> {ok, boolean()} | {error, binary()}.
fully_accelerated(Model) ->
    tflite_beam_nif:litert_compiled_model_fully_accelerated(Model).

%% @doc Whether all operations run on GPU or NPU, with no CPU execution.
-spec non_cpu_fully_accelerated(reference()) -> {ok, boolean()} | {error, binary()}.
non_cpu_fully_accelerated(Model) ->
    tflite_beam_nif:litert_compiled_model_non_cpu_fully_accelerated(Model).

%% @doc Duration of the last native inference in nanoseconds, or `undefined'
%% if no inference has succeeded yet.
-spec last_inference_duration(reference()) -> {ok, non_neg_integer() | undefined} | {error, binary()}.
last_inference_duration(Model) ->
    tflite_beam_nif:litert_compiled_model_last_inference_duration(Model).

%% @doc Total graph node count before delegation and per-accelerator delegated
%% node and partition counts.
-spec delegation_metrics(reference()) -> {ok, delegation_metrics()} | {error, binary()}.
delegation_metrics(Model) ->
    tflite_beam_nif:litert_compiled_model_delegation_metrics(Model).

%% @doc The byte size of each input and output buffer.
-spec io_sizes(reference()) -> {ok, {[non_neg_integer()], [non_neg_integer()]}} | {error, binary()}.
io_sizes(Model) ->
    tflite_beam_nif:litert_compiled_model_io_sizes(Model).

%% @doc
%% Every profiling event recorded so far, oldest first.
%%
%% Empty unless the model was built with `profile => true'. Each event is a map
%% of `tag', `us', `type' and `source'.
%%
%% `type' and `source' are named against LiteRT's enumeration constants rather
%% than passed through as numbers, so an upstream renumbering cannot quietly
%% change what one means; a type this build has no name for arrives as its
%% number. Telemetry events are included and carry a sentinel in place of a
%% duration, which is why `summarise_profile/1' drops them.
%%
%% The buffer behind this is fixed and large: a compiled model asks for
%% 512 * 1024 entries in LiteRT 2.5.0, not the 10240 a bare profiler defaults
%% to. So a long-lived model does not grow without bound, but neither will it
%% overflow soon. Reset it when you want to measure a change rather than to keep
%% it in check.
-spec profile(reference()) -> {ok, [event()]} | {error, binary()}.
profile(Model) ->
    profile(Model, 0).

%% @doc
%% The most recent `Limit' profiling events, oldest first, or all of them when
%% `Limit' is zero.
%%
%% Worth using on a long-lived model. Events accumulate until the buffer's
%% 512 * 1024 entries are full, and asking for all of them then builds half a
%% million maps in one call.
%%
%% `Limit' bounds the maps, not the reading. LiteRT will not hand over part of
%% a backlog, so every call copies whatever `pending_events/1' reports, at 104
%% bytes an event and twice over while LiteRT builds its own copy: a full
%% buffer is about 109 MiB no matter how few events were asked for. That is
%% nothing on a workstation and fatal on a board with 256 MB, so on a small
%% target read often or call `reset_profile/1', and check `pending_events/1'
%% rather than discovering it.
-spec profile(reference(), event_limit()) -> {ok, [event()]} | {error, binary()}.
profile(Model, Limit) when is_integer(Limit), Limit >= 0, Limit =< 2147483647 ->
    tflite_beam_nif:litert_compiled_model_profile(Model, Limit).

%% @doc
%% How many profiling events are waiting, without reading them.
%%
%% Zero for a model built without `profile => true'. This is what sizes the
%% copy `profile/2' has to make, so it is the number to look at before calling
%% it on a memory-constrained target.
-spec pending_events(reference()) -> {ok, non_neg_integer()} | {error, binary()}.
pending_events(Model) ->
    tflite_beam_nif:litert_compiled_model_pending_events(Model).

%% @doc Run the model and collect whatever counters the accelerator reports.
-spec run_with_metrics(reference(), [binary()]) ->
    {ok, {[binary()], [{binary(), metric_value()}]}} | {error, binary()}.
run_with_metrics(Model, Inputs) ->
    run_with_metrics(Model, Inputs, 0).

%% @doc
%% Run the model with metrics collection bracketing the inference.
%%
%% An options map may set `detail_level', `host_timing' and `extra_metrics'.
%% `host_timing => true' appends `<<"tflite_beam_run_us">>', measured inside the
%% NIF across input transfer, synchronous inference and output transfer. It
%% excludes queue waiting and metrics collection. All options are off or empty
%% by default. Extra metrics are `{Name, Value}' tuples; names and string values
%% are binaries without NUL bytes, and integers must fit in signed 64 bits.
%%
%% Usually the counters come back empty. Filling them in is the accelerator's
%% job, through two entries of its definition that are allowed to be null, so an
%% empty list means nobody offered anything rather than that something went
%% wrong. LiteRT 2.5.0's ML Drift GPU backend can report intermediate and
%% constant tensor memory. Which counters appear depends on the loaded plugin.
%%
%% Collection brackets the run rather than being started and stopped on its own,
%% because a backend asked to report on an interval containing no inference has
%% nothing to report on. Use `profile/1' for operator timings.
-spec run_with_metrics(reference(), [binary()], detail_level() | metrics_options()) ->
    {ok, {[binary()], [{binary(), metric_value()}]}} | {error, binary()}.
run_with_metrics(Model, Inputs, DetailLevel)
        when is_list(Inputs), is_integer(DetailLevel),
             DetailLevel >= 0, DetailLevel =< 2147483647 ->
    tflite_beam_nif:litert_compiled_model_run_with_metrics(Model, Inputs, DetailLevel);
run_with_metrics(Model, Inputs, Options) when is_list(Inputs), is_map(Options) ->
    case maps:keys(Options) -- [detail_level, host_timing, extra_metrics] of
        [] ->
            tflite_beam_nif:litert_compiled_model_run_with_metrics(
                Model, Inputs, maps:get(detail_level, Options, 0),
                maps:get(host_timing, Options, false), maps:get(extra_metrics, Options, []));
        _ ->
            {error, <<"unknown metrics option">>}
    end.

%% @doc Which process this model belongs to, or `undefined' if nobody has
%% claimed it. Answers `{error, _}' while another caller is inside the model,
%% because the answer is read under the same lock that call holds.
-spec controlling_process(reference()) -> {ok, pid()} | undefined | {error, binary()}.
controlling_process(Model) when is_reference(Model) ->
    tflite_beam_nif:litert_compiled_model_get_controlling_process(Model).

%% @doc
%% Give the model to `Pid', after which every other process is refused.
%%
%% Unclaimed is the default and stays the default: a model nobody has claimed is
%% usable from wherever its reference reaches, which is what this module is for.
%% Claiming is how `tflite_beam_litert_compiled_model_server' makes its promise
%% enforced rather than a convention, and it is available here for anyone
%% building their own owner. A claim whose process has died is released, so a
%% model is never stranded.
-spec controlling_process(reference(), pid()) -> ok | {error, binary()}.
controlling_process(Model, Pid) when is_reference(Model), is_pid(Pid) ->
    tflite_beam_nif:litert_compiled_model_set_controlling_process(Model, Pid).

%% @doc Forget the events recorded so far and keep recording.
-spec reset_profile(reference()) -> ok | {error, binary()}.
reset_profile(Model) ->
    tflite_beam_nif:litert_compiled_model_reset_profile(Model).

%% @doc
%% `profile/1' folded into per-operator totals.
%%
%% Returns maps of `tag', `kind', `count' and `us', sorted slowest first, over
%% operator events only. A map rather than a tuple so that a field can be added
%% later without breaking every caller that matched on position.
%%
%% The events LiteRT records are nested. An `Invoke' encloses the operators it
%% ran, and `AllocateTensors' and LiteRT's own buffer handling sit beside them,
%% so folding everything together would count operators twice and put `Invoke'
%% at the top of a list that claims to name the slowest operator. Only operator
%% events are folded here; everything else is still in `profile/1'.
%%
%% Nesting does not stop there, which is why `Kind' is in the tuple rather than
%% summed away. A `delegate_operator' is an operator *inside* a delegate, and
%% its time can already be counted in the enclosing `delegate_profiled' entry
%% for the fused operation. LiteRT's own summariser keeps the two apart for the
%% same reason. Totals within one `Kind' are additive; totals across kinds are
%% not.
-spec summarise_profile(reference()) -> {ok, [summary_entry()]} | {error, binary()}.
summarise_profile(Model) ->
    case profile(Model, 0) of
        {ok, Events} ->
            Totals = lists:foldl(
                fun(E, Acc) ->
                    case operator_kind(maps:get(type, E)) of
                        not_an_operator ->
                            Acc;
                        Kind ->
                            maps:update_with({maps:get(tag, E), Kind},
                                             fun({C, U}) -> {C + 1, U + maps:get(us, E)} end,
                                             {1, maps:get(us, E)}, Acc)
                    end
                end, #{}, Events),
            Entries = [#{tag => Tag, kind => Kind, count => C, us => U}
                       || {{Tag, Kind}, {C, U}} <- maps:to_list(Totals)],
            {ok, lists:sort(fun(#{us := A}, #{us := B}) -> A >= B end, Entries)};
        Error ->
            Error
    end.

%% Of the event types, only these three are an operator running. DEFAULT
%% encloses them and the rest are not operators, so naming the three is the
%% whole filter: telemetry, which carries a sentinel where a duration would go,
%% is excluded by being none of them.
operator_kind(operator) -> operator;
operator_kind(delegate_operator) -> delegate_operator;
operator_kind(delegate_profiled) -> delegate_profiled;
operator_kind(_) -> not_an_operator.

accelerator_set([]) ->
    {error, <<"name at least one accelerator; [] selects nothing to run on">>};
accelerator_set(List) when is_list(List) ->
    accelerator_bits(List, 0);
accelerator_set(Other) ->
    {error, iolist_to_binary(
        io_lib:format("accelerators must be a list, got ~p", [Other]))}.

accelerator_bits([], Acc) -> {ok, Acc};
accelerator_bits([A | Rest], Acc) ->
    case accelerator_bit(A) of
        {ok, Bit} -> accelerator_bits(Rest, Acc bor Bit);
        Error -> Error
    end;
accelerator_bits(_, _) ->
    {error, <<"accelerators must be a proper list">>}.

accelerator_bit(cpu) -> {ok, 1};
accelerator_bit(gpu) -> {ok, 2};
accelerator_bit(npu) -> {ok, 4};
accelerator_bit(Other) ->
    {error, iolist_to_binary(
        io_lib:format("~p is not an accelerator; expecting cpu, gpu or npu", [Other]))}.

%% The index crosses into the NIF through enif_get_int, so anything outside the
%% C int range is refused here where it can be named rather than there where it
%% looks like a parse failure.
signature_index(_Env, _Path, Index) when is_integer(Index), Index >= 0,
                                         Index =< 2147483647 ->
    {ok, Index};
signature_index(_Env, _Path, Index) when is_integer(Index) ->
    {error, iolist_to_binary(
        io_lib:format("signature index ~p is outside 0..2147483647", [Index]))};
signature_index(Env, Path, Key) when is_list(Key) ->
    case to_binary(Key) of
        {ok, Binary} -> signature_index(Env, Path, Binary);
        Error -> Error
    end;
signature_index(Env, Path, Key) when is_binary(Key) ->
    case check_no_nul(Key, <<"signature key">>) of
        ok -> signature_index_by_key(Env, Path, Key);
        Error -> Error
    end;
signature_index(_Env, _Path, Other) ->
    {error, iolist_to_binary(
        io_lib:format("signature must be an index or a key, got ~p", [Other]))}.

signature_index_by_key(Env, Path, Key) ->
    case tflite_beam_nif:litert_model_signatures(Env, Path) of
        {ok, Keys} ->
            case index_of(Key, Keys, 0) of
                not_found ->
                    {error, iolist_to_binary(
                        [<<"no signature named ">>, Key, <<" in this model">>])};
                Index ->
                    {ok, Index}
            end;
        Error ->
            Error
    end.

%% list_to_binary/1 raises on anything outside a byte range, so a perfectly
%% ordinary Unicode string would throw where every sibling returns an error.
to_binary(List) ->
    try unicode:characters_to_binary(List) of
        Binary when is_binary(Binary) -> {ok, Binary};
        _ -> {error, <<"expecting text, which this is not">>}
    catch
        error:badarg -> {error, <<"expecting text, which this is not">>}
    end.

%% Everything here reaches C as a NUL terminated string, so a NUL inside one
%% would not be rejected, it would silently shorten it and name something else.
check_no_nul(Binary, What) ->
    case binary:match(Binary, <<0>>) of
        nomatch -> ok;
        _ -> {error, iolist_to_binary([<<"the ">>, What, <<" contains a zero byte">>])}
    end.

index_of(_Key, [], _N) -> not_found;
index_of(Key, [Key | _], N) -> N;
index_of(Key, [_ | Rest], N) -> index_of(Key, Rest, N + 1).

precision_value(default) -> {ok, 0};
precision_value(fp16) -> {ok, 1};
precision_value(fp32) -> {ok, 2};
precision_value(fp16_with_fp32_accum) -> {ok, 3};
precision_value(Other) ->
    {error, iolist_to_binary(
        io_lib:format("~p is not a precision; expecting default, fp16, fp32 or "
                      "fp16_with_fp32_accum", [Other]))}.
