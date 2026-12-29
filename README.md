# TFLiteBEAM

TensorFlow Lite BEAM bindings with optional EdgeTPU support.

[![Hex.pm](https://img.shields.io/hexpm/v/tflite_beam.svg?style=flat&color=blue)](https://hex.pm/packages/tflite_beam)
[![Coverage Status](https://coveralls.io/repos/github/cocoa-xu/tflite_beam/badge.svg?branch=main)](https://coveralls.io/github/cocoa-xu/tflite_beam?branch=main)

| OS               | Arch    | ABI       | Build Status | Has Precompiled Library |
|------------------|---------|-----------|--------------|-------------------------|
| Ubuntu 20.04     | x86_64  | gnu       | [![CI](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml/badge.svg)](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml) | Yes |
| Ubuntu 20.04     | arm64   | gnu       | [![CI](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml/badge.svg)](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml) | Yes |
| Ubuntu 20.04     | armv7l  | gnueabihf | [![CI](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml/badge.svg)](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml) | Yes |
| Ubuntu 20.04     | armv6   | gnueabihf | [![CI](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml/badge.svg)](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml) | Yes |
| Ubuntu 20.04     | riscv64 | gnu       | [![CI](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml/badge.svg)](https://github.com/cocoa-xu/tflite_beam/actions/workflows/linux-precompile.yml) | Yes |
| macOS 15 Sequoia | x86_64  | darwin    | [![CI](https://github.com/cocoa-xu/tflite_beam/actions/workflows/macos-precompile.yml/badge.svg)](https://github.com/cocoa-xu/tflite_beam/actions/workflows/macos-precompile.yml) | Yes |
| macOS 15 Sequoia | arm64   | darwin    | [![CI](https://github.com/cocoa-xu/tflite_beam/actions/workflows/macos-precompile.yml/badge.svg)](https://github.com/cocoa-xu/tflite_beam/actions/workflows/macos-precompile.yml) | Yes |


## Delegates

`tflite_beam_interpreter_builder:build/2` attaches an XNNPACK delegate for you,
unless you have attached one yourself. TfLite would otherwise apply XNNPACK on its
own, invisibly, inside `allocate_tensors/1` -- with a thread count nothing could
reach and no way to decline it. The acceleration is the same; where it happens is
now visible, and `set_num_threads/2` still reaches it.

```erlang
{ok, Resolver} = tflite_beam_ops_builtin_builtin_resolver:new(),
{ok, Builder} = tflite_beam_interpreter_builder:new(Model, Resolver),

%% your own delegate instead of the default one
{ok, Delegate} = tflite_beam_delegate:xnnpack(#{num_threads => 4}),
ok = tflite_beam_interpreter_builder:add_delegate(Builder, Delegate),

ok = tflite_beam_interpreter_builder:build(Builder, Interpreter).
```

`tflite_beam_delegate:available/0` lists the delegate kinds this build can create:
XNNPACK on every target except armv6 and armv7l, where nothing is attached and
inference runs as it always has.

To go back to TfLite delegating by itself, ask the resolver for it:

```erlang
{ok, Resolver} = tflite_beam_ops_builtin_builtin_resolver:new(#{apply_default_delegates => true}),
```

A delegate must outlive every interpreter built from the builder it was added to,
so there is no way to detach or free one: the builder and each interpreter hold it
for as long as they need it, and it goes when they do.

### Delegates from a shared library

Anything implementing TfLite's delegate plugin interface --
`tflite_plugin_create_delegate` and `tflite_plugin_destroy_delegate` -- can be
loaded at runtime, which covers Edge TPU, a GPU delegate built elsewhere, and
vendor delegates this library knows nothing about:

```erlang
{ok, Delegate} = tflite_beam_delegate:external("/opt/lib/libvendor_delegate.so",
                                               #{device => 0, precision => fp16}),
ok = tflite_beam_interpreter_builder:add_delegate(Builder, Delegate).
```

Options are handed to the plugin as strings, which is the whole of that ABI, so
atoms and integers are converted and at most 256 pairs fit. What the keys mean is
the plugin's business. The path is resolved to an absolute one before loading,
because the loader is asked for exactly the file named -- a bare `libfoo.so` would
otherwise be searched for wherever the system looks, which is rarely where anyone
means. The library is not unloaded afterwards.

## Checked on real hardware

Before 1.0.0 the same picture went through every route this library offers, on
one machine: an M4 Max running macOS, with a USB Coral attached. The model is
`mobilenet_v2_1.0_224_inat_bird_quant.tflite` from tflite_elixir's test data, the
GPU plugins are [`tflite_delegate_plugins`][plugins] built against the same LiteRT
2.2.0, and the CPU output is byte for byte the golden file the tests check
against.

| route | top-1 | top-5 against CPU | max abs diff (u8) | per run |
|---|---|---|---|---|
| CPU, `tflite_beam_interpreter:new/1` (XNNPACK) | 923 | same | 0 | 7.2 ms |
| Metal, delegate plugin | 923 | same | 2 | 0.9 ms |
| OpenCL, delegate plugin | 923 | fifth place differs | 9 | 2.5 ms |
| Edge TPU, `make_edge_tpu_interpreter/2` and `edge_tpu_delegate/0` | 923 | same | 4 | 10 ms |
| LiteRT compiled model, `[cpu]` | 923 | same | 0 | 7.2 ms |
| LiteRT compiled model, `[gpu]`, Metal accelerator | 923 | same | 2 | 0.8 ms |

The GPU differences are float16 arithmetic and the Edge TPU's is its own
quantisation. Every GPU and TPU route took the whole graph as one node. Timings
are a mean over 30 runs and are for orientation, not a benchmark.

## LiteRT compiled models, and seeing where the time goes

Needs the LiteRT API, which is a build option. Installing a precompiled binary,
set `TFLITE_BEAM_ENABLE_LITERT_API=true` and the variant carrying it is fetched
instead of the plain one; building from source, the same variable turns it on.
Without it every function here answers `{error, <<"the LiteRT API was not
compiled into this build...">>}`, and `available/0` says so before you call one.

armv6 and armv7l have no such variant. They build with XNNPACK off, and LiteRT's
CPU accelerator is XNNPACK, so the library would link with
`TfLiteXNNPackDelegate*` undefined and fail to load. Asking for the API there is
a configure error that says as much.

A LiteRT compiled model is a second way to run a model, beside the interpreter.
It is not a faster one. Measured on an M4 Max against `mobilenet_v2_1.0_224`,
50 runs each, an interpreter with a GPU plugin attached and a compiled model on
the GPU land in the same band, because underneath they are the same delegate:

| | us/run |
|---|---|
| interpreter, CPU | 2205 to 2272 |
| interpreter + GPU plugin | 772 to 943 |
| compiled model, CPU | 2186 to 2212 |
| compiled model, GPU | 1076 to 1394 |

The GPU rows do not overlap: over three runs the interpreter with a plugin was
the faster of the two. Both reach the GPU through the same delegate, so read
this as "a compiled model buys no speed" rather than as a ranking of two
different engines.

What it has and the interpreter does not is a profiler. It reports every
operator, how long it took, and which of them an accelerator claimed:

```erlang
{ok, Env}   = tflite_beam_litert_compiled_model:environment("/opt/lib"),
{ok, Model} = tflite_beam_litert_compiled_model:new(Env, "model.tflite",
                  #{accelerators => [gpu], precision => fp32, profile => true}),
{ok, [Out]} = tflite_beam_litert_compiled_model:run(Model, [Input]),
{ok, Slow}  = tflite_beam_litert_compiled_model:summarise_profile(Model).
```

On the CPU `summarise_profile/1` names XNNPACK's kernels, and on the GPU it
shows the whole graph collapsed into one delegate node. LiteRT's own buffer
handling is not an operator and is not in that summary; it is in `profile/1`,
and is shown here beside them because it is what the overhead looks like:

```erlang
%% summarise_profile/1, on the CPU: seven entries, XNNPACK's kernels named
#{tag => <<"Convolution (NHWC, F32) DWConv">>,  kind => delegate_profiled,
  count => 850,  us => 55618}
#{tag => <<"Fully Connected (NC, PF32) GEMM">>, kind => delegate_profiled,
  count => 1750, us => 45187}

%% and on the GPU: one entry, the whole graph in a single delegate node
#{tag => <<"TfLiteMetalDelegate">>, kind => operator, count => 50, us => 79683}
```

`summarise_profile/1` returns maps of `tag`, `kind`, `count` and `us` so a field
can be added later without breaking a caller that matched on position, and
`profile/1` names LiteRT's enumerations against its constants rather than passing
the numbers through, so an upstream renumbering cannot quietly change what one
means. A type this build has no name for still arrives as its number.

`kind` is in the map because the categories can nest: a `delegate_operator` runs
inside a delegate and its time may already be counted in the enclosing
`delegate_profiled` entry. Totals within one kind add up; totals across kinds do
not. LiteRT's own buffer handling is not an operator and is in `profile/1` rather
than the summary.

Profiling cost at most 1.05x on the CPU here and nothing measurable on the GPU,
where the whole graph is one delegate node and there is no per-operator boundary
left to time. A graph an accelerator splits into many nodes has many more
boundaries, so measure your own.

The directory handed to `environment/1` is where LiteRT looks for a GPU
accelerator plugin. Without one, asking for `[gpu]` fails rather than quietly
running on the CPU. [`tflite_delegate_plugins`][plugins] builds plugins that
answer both this and the delegate interface above from one file.

`fully_accelerated/1` means every operation was delegated, including to CPU
XNNPACK. `non_cpu_fully_accelerated/1` only returns `{ok, true}` when the whole
model runs on GPU or NPU with no CPU execution. `delegation_metrics/1` reports
the total node count before delegation along with each accelerator's delegated
node and partition counts. `last_inference_duration/1` returns the native
inference duration of the most recent run in nanoseconds (or `undefined` before
any run), and `runtime_abi_version/0` reports the LiteRT runtime ABI version.

`run_with_metrics/3` accepts a detail level or an options map:

```erlang
{ok, {Outputs, Metrics}} = tflite_beam_litert_compiled_model:run_with_metrics(
    Model, [Input], #{host_timing => true,
                      extra_metrics => [{<<"batch_size">>, 1}]}).
```

`host_timing` adds `<<"tflite_beam_run_us">>`, the microseconds spent transferring
inputs, running synchronous inference and transferring outputs. Queue waiting
and metrics collection are excluded. Extra metrics are data, not callbacks;
names and string values are binaries without NUL bytes, and integer values fit
in signed 64 bits. Both options default to off or empty. Accelerator counters
are returned first, followed by host timing and extra metrics. LiteRT 2.5.0's
ML Drift GPU plugin can report intermediate and constant tensor memory; a
backend that supplies no counters still returns an empty list by default.

To compare inference and metrics overhead on a local model, compile
`scripts/benchmark_litert.erl` into a temporary directory and run it with the
model path, runs per round and optional input binary paths:

```sh
erlc -o /tmp scripts/benchmark_litert.erl
erl -noshell -pa /tmp _build/default/lib/tflite_beam/ebin \
    -run benchmark_litert main -extra test/models/multi_add.bin 500
```

It warms each mode, rotates their order over seven rounds, checks every output,
and reports mean, median, p95 and p99 latency in microseconds. Set
`LITERT_BENCHMARK_ACCELERATOR=gpu` and `LITERT_RUNTIME_LIBRARY_DIR` to compare a
GPU plugin; the default is CPU. Missing input paths use zero-filled inputs.
Use `LITERT_BENCHMARK_ACCELERATOR=gpu_cpu` to explicitly allow mixed GPU and CPU
execution. `LITERT_BENCHMARK_BACKEND_OPTIONS` accepts an Erlang backend map, for
example `#{cpu => #{num_threads => 4}}`, to compare settings with the same
measurement procedure.

To measure tensor handle creation and full registry cleanup, compile
`scripts/benchmark_registry.erl` and `test/tflite_beam_test_models.erl` into
`/tmp`, then run `benchmark_registry main` with the same code paths and
`TFLITE_BEAM_ENABLE_FAULT_INJECTION=1`. It checks the number of live entries
and waits for both registries to empty before recording cleanup time.

[plugins]: https://github.com/cocoa-xu/tflite_delegate_plugins

### Backend settings and weight sharing

`new/3` accepts a `backend_options` map. The server and isolated wrappers pass
the same settings through. For example, to use four CPU threads:

```erlang
{ok, Model} = tflite_beam_litert_compiled_model:new(Env, "model.tflite", #{
    backend_options => #{cpu => #{num_threads => 4}}
}).
```

`backend_options/1` validates a configuration without loading a model or needing
vendor hardware and returns the native option identifiers and serialized
payloads. Settings use LiteRT's typed C API; unknown backends, keys and enum
values return errors. Top-level `precision` is merged into the same GPU payload
as its backend settings, and top-level `profile` is merged into the `runtime`
payload.

| Backend | Supported settings |
|---|---|
| `cpu` | `num_threads` (-1 or positive), `kernel_mode` (`delegate`, `reference`, `builtin`), `enable_ynnpack`, `xnnpack_flags` (uint32), `hint_fully_delegated_to_single_delegate`, `weight_cache_path`, `weight_cache_fd` |
| `gpu` | `constant_tensors_sharing`, `use_ir_model`, `use_metal_argument_buffers`, `metal_residency_set`, `hint_fully_delegated_to_single_delegate`, `enable_fast_tuning`, `enable_op_profiling`, `enable_op_profiling_detailed_report`, `debug_delegate_partition`, `partition_only` (booleans); `debug_first_delegate_node_index`, `debug_last_delegate_node_index` (non-negative integers) |
| `apple_coreai` | `compute_unit` (`auto`, `cpu`, `gpu`, `neural_engine`), `model_cache_directory` (binary), `keep_model_cache`, `use_runtime_owned_buffers`, `use_borrowed_io` (booleans) |
| `arm_vulkan_ml` (alias `arm`) | `enable_just_in_time`, `dump_op_timings`, `float_fallback` (booleans) |
| `compiler` | `partition_strategy` (`default`, `weakly_connected`, `acyclic`), `max_partitions` (non-negative integer), `reject_partial_compilation` (boolean), `positional_input_shapes` (`[{SignatureKey, Dims}]`), `tensor_input_shapes` and `signature_input_shapes` (`[{SignatureKey, Name, Dims}]`, where dims are positive or `-1`) |
| `runtime` | `error_reporter_mode` (`none`, `stderr`, `buffer`), `compress_quantization_zero_points`, `disable_delegate_clustering` (booleans), `selected_signatures` (non-empty list of unique non-empty binaries) |
| `samsung` | `enable_large_model_support` (boolean), `soc_model` (binary) |
| `webnn` | `device_preference` (`cpu`, `gpu`, `npu`), `power_preference` (`default`, `high_performance`, `low_power`), `precision` (`fp32`, `fp16`) |
| `intel_openvino` | `enable_weight_sharing` (boolean), `performance_mode` (`latency`, `throughput`, `cumulative_throughput`), `dump_ovir_dir` (binary) |
| `google_tensor` | `input_coherency`, `output_coherency`: lists of `{Signature, Tensor, Boolean}` |
| `mediatek` | `gemma_compiler_optimizations`, `use_get_supported_operations` (booleans); `performance_mode` (`low_power`, `fast_single_answer`, `sustained_speed`, `turbo_boost`); `boost_hint` (`0..100`); `option_bundle`, `option_bundle_decode`, `option_bundle_prefill` (binaries) |
| `qualcomm` | `enable_weight_sharing`, `htp_dlbc`, `htp_dlbc_weights`, `htp_context_init_acceleration` (booleans); `graph_priority` (`default`, `low`, `normal`, `normal_high`, `high`); `op_name_format` (`basic`, `detailed`); `htp_weight_sharing_channel_tile_size` (int32); `htp_device_id`, `htp_file_read_memory_budget_mb` (uint32); `backend` (`undefined`, `gpu`, `htp`, `dsp`, `ir`, `lpai`); `htp_pd_session`, `dsp_pd_session` (`unsigned`, `signed`, `adaptive`); `dsp_encoding` (`static`, `dynamic`); `dsp_performance_mode`; `lpai_target` (`x86`, `arm`, `adsp`, `tensilica`); `lpai_fps`, `lpai_ftrt_ratio` (positive uint32); `lpai_client_perf_type` (`default`, `real_time`, `non_real_time`); `lpai_core_affinity` (`default`, `soft`, `hard`); `lpai_core_selection` (uint32); `qnn_lib_dir`, `dsp_skel_dir`, `tensor_dump_dir`, `lpai_prepare_config`, `graph_transform` (binaries) |

Qualcomm DSP performance modes are `default`, `sustained_high_performance`,
`burst`, `high_performance`, `power_saver`, `low_power_saver`, `high_power_saver`,
`low_balanced` and `balanced`. Backend strings are binaries without controls,
quotes or backslashes, because LiteRT's payload serializers do not escape them.
Compiler signature keys also exclude `@` and single quotes; coherency names also
exclude colon, equals and spaces. `arm` and `arm_vulkan_ml` are aliases for the
same backend (`ArmVulkanML`) and cannot both be set at once.

CPU cache paths and descriptors are mutually exclusive; keep a supplied file
descriptor available while compiling. YNNPACK requires a runtime built with it.
GPU `partition_only` is for checking whether a model can be fully delegated on a
host without a GPU: only the WebGPU backend supports it, and a model compiled
with it cannot be run.
GPU constant sharing and Intel/Qualcomm weight sharing apply between subgraphs
where the backend supports them. Intel enables sharing by default. MediaTek
bundles only affect its Gemma compiler optimizations. Vendor settings require
the corresponding SDK and compatible plugin; this library does not bundle
those SDKs. They do not improve execution on an unrelated CPU or Edge TPU.

The official LiteRT 2.3.0 Metal plugin rejects uint8 weights when constant tensor
sharing is enabled. Leave `constant_tensors_sharing` disabled for those models.
Allowing CPU fallback does not recover a delegate compilation failure.

### Inspecting and rewriting graph options

The experimental `tflite_beam_litert_model` API reads subgraph connectivity and
options for OneHot, SplitV, Conv3dTranspose, LocalResponseNormalization and
StableHLO composite operators. It can rewrite OneHot's `axis`, SplitV's
`num_splits`, Conv3dTranspose's padding/strides/dilations/activation, and
StableHLO composite's name, decomposition subgraph, version and attributes:

```erlang
{ok, Graphs} = tflite_beam_litert_model:inspect(Env, "model.tflite"),
{ok, Binary} = tflite_beam_litert_model:rewrite(Env, "model.tflite", [
    #{subgraph => 0, operator => 0, options => #{axis => -1}}
]),
ok = file:write_file("rewritten.tflite", Binary).
```

Both functions accept a path or `{buffer, Binary}`. Indices come from `inspect/2`;
other operator codes are returned as their LiteRT enum numbers. Unexposed
operator options appear as empty maps. Rewrites happen in a private model and
preserve tensor shapes, connections and signatures. Keep the options consistent
with those shapes. SplitV's count must match its existing outputs. Composite
attributes must be a valid FlexBuffers map, and recursive decompositions are
refused. No Erlang or C callbacks are needed.

LiteRT's public builder has no standalone creation or commit functions, and its
public serialization is disabled in builds without NPU support. This binding
uses the pinned runtime's internal builder and serializer to make these edits
available in CPU and GPU builds. This is why the graph API is experimental.

### One model, one process

A compiled model owns one set of input and output buffers for its whole life,
and LiteRT does not promise its compiled model API is safe to enter from two
threads at once. So a second caller arriving while one is inside the model is
**refused**:

```erlang
{error, <<"compiled model is in use by another caller">>}
```

That is honest but it is not a queue. `tflite_beam_litert_compiled_model_server`
is the queue: it holds the model in one process, so callers wait their turn
instead of being told to come back.

```erlang
{ok, Server} = tflite_beam_litert_compiled_model_server:start_link(Env, "model.tflite",
                   #{accelerators => [gpu]}),
{ok, Outputs} = tflite_beam_litert_compiled_model_server:run(Server, [Input]).
```

Same split as `tflite_beam_interpreter` and `tflite_beam_interpreter_server`:
the direct module stays exactly as it is for callers who would rather serialise
access themselves.

### Or on a node of its own

Both of those run LiteRT inside the emulator, which is fast and is the right
default. It is also unconditional: a NIF cannot be interrupted, so a
segmentation fault in an accelerator plugin, a delegate that aborts, or an
inference that never returns takes the whole virtual machine with it, along with
every other model and every process that had nothing to do with it.

Whether that is acceptable depends on where the model came from, so it is a
choice rather than a decision made here.
`tflite_beam_litert_compiled_model_isolated` starts a second Erlang node, builds
the model there and forwards calls to it:

```erlang
{ok, Server} = tflite_beam_litert_compiled_model_isolated:start_link(
                   #{model_path => "model.tflite", accelerators => [cpu]}),
{ok, Outputs} = tflite_beam_litert_compiled_model_isolated:run(Server, [Input]).
```

Kill that node and the call returns `{error, Binary}`, this VM carries on, and a
supervisor starts another. What it costs: inputs and outputs are copied between
nodes twice per call, starting a node took about 200ms here, and the emulator
has to be distributed, which `start_link/1` arranges if nothing else has.

The server claims the model with
`tflite_beam_litert_compiled_model:controlling_process/2`, so the promise is
enforced rather than conventional: a `with/2` callback that keeps the reference
and uses it from somewhere else afterwards is refused. Claiming is opt-in and
available to anyone building their own owner, and a claim whose process has died
is released rather than stranding the model.

Before that refusal existed, four processes running twenty-five inferences each
against one shared model, each checking the answer to its own input, got a
handful of answers belonging to a different process with nothing to say which
ones. That is what the refusal is for.

## Threading

An interpreter, and any delegate attached to it, belongs to one process at a time.
TfLite documents `tflite::Interpreter` as not thread-safe and leaves serialising
access to the caller, and `invoke/1` runs on a dirty scheduler, so two processes
sharing one interpreter really do run it on two OS threads at once.

The direct API mirrors the C API, which means feeding an interpreter, running it
and reading the result back are three separate calls -- and nothing in the C API
says they have to be treated as one. Two processes taking turns badly get each
other's answers: measured on a real model, 147 wrong results in 400 calls,
silently and without a crash.

The guard described below now refuses most of those, and `predict/2` no longer
reads the output tensors after an invoke it was refused. What is left is the gap
between the three calls, which no per-call guard can close: the same measurement
today gives 6 wrong answers in 400 rather than 147. Six is not zero, so if more
than one process touches an interpreter, use the server.

**If you want that handled for you, use `tflite_beam_interpreter_server`:**

```erlang
{ok, Server} = tflite_beam_interpreter_server:start_link(ModelPath),
Output = tflite_beam_interpreter_server:predict(Server, [Input]).
```

The interpreter lives inside that process, so feeding, running and reading back is
one step nothing can interleave with, and concurrent callers each get the answer to
their own input. Use `with/2` for the sequences `predict/2` does not cover.

The direct API is unchanged and stays available. Two things guard it:

- Calls that genuinely overlap in time are refused rather than allowed to race.
  This is always on and costs a `trylock` on the uncontended path.
- `tflite_beam_interpreter:controlling_process/2` gives an interpreter to one
  process, after which every other process is refused whether it overlaps or not.
  It follows `gen_tcp:controlling_process/2`: while an interpreter belongs to
  nobody any process may take it, and once it belongs to someone only that process
  may hand it on. A controlling process that dies releases it.

Delegates are the same story: nothing documents a `TfLiteDelegate` as safe to back
two interpreters simultaneously, and XNNPACK's demonstrably is not.

## Coral Support

libedgetpu is itself a TfLite delegate plugin, so an Edge TPU can be attached like
any other delegate -- which means it composes with `set_num_threads/2` and with
whatever else is on the builder:

```erlang
{ok, Delegate} = tflite_beam_coral:edge_tpu_delegate(),
ok = tflite_beam_interpreter_builder:add_delegate(Builder, Delegate),
ok = tflite_beam_interpreter_builder:build(Builder, Interpreter).
```

`tflite_beam_coral:make_edge_tpu_interpreter/2` still works and is unchanged. It
builds its own interpreter internally, though, so nothing set on a builder reaches
it; the delegate above is the composable route. Asking for a device that is not
there is an ordinary `{error, Reason}` from `edge_tpu_delegate/1`.

Both routes have been checked to produce identical output on a USB Coral
accelerator, running `mobilenet_v2_1.0_224_inat_bird_quant_edgetpu.tflite` against
libedgetpu 0.1.14 on macOS arm64.

### Dependencies
For macOS
```shell
# only required if not using precompiled binaries
# for compiling libusb
brew install autoconf automake
```

For some Linux OSes you need to manually execute the following command to update udev rules, otherwise, libedgetpu will fail to initialize Coral devices.

```shell
bash "3rd_party/cache/${TFLITE_BEAM_CORAL_LIBEDGETPU_RUNTIME}/edgetpu_runtime/install.sh"
```

### Compile-Time Environment Variable
- `TFLITE_BEAM_PREFER_PRECOMPILED`

  Use precompiled binaries when `TFLITE_BEAM_PREFER_PRECOMPILED` is `true`. Otherwise, this library will compile from source.

  Defaults to `true`.

- `TFLITE_BEAM_USE_CCACHE`

  Control whether source builds use `ccache` as the CMake compiler launcher.
  Accepted values are `auto` (use `ccache` when found in `PATH`), `true` (require `ccache`), and `false` (disable `ccache`).

  Defaults to `auto`.

- `TFLITE_BEAM_CORAL_SUPPORT`

  Enable Coral Support.

  Defaults to `true`.

- `TFLITE_BEAM_CORAL_USB_THROTTLE`

  Throttling USB Coral Devices. Please see the official warning here, [google-coral/libedgetpu](https://github.com/google-coral/libedgetpu#warning).

  Defaults to `true`.

  Note that only when `TFLITE_BEAM_CORAL_USB_THROTTLE` is set to `NO`, `:tflite_beam` will use the non-throttled libedgetpu libraries.

- `TFLITE_BEAM_CORAL_LIBEDGETPU_LIBRARIES`

  Choose which ones of the libedgetpu libraries to copy to the `priv` directory of the `:tflite_beam` app.

  Default value is `native` - only native libraries will be downloaded and copied. `native` corresponds to the host OS and CPU architecture when compiling this library.

  When set to a specific value, e.g, `darwin_arm64` or `darwin_x86_64`, then the corresponding one will be downloaded and copied. This option is expected to be used for cross-compiling, like with nerves.

  Available values for this option are:

  | Value            | OS/CPU              |
  |------------------|---------------------|
  | `aarch64`        | Linux arm64         |
  | `armv7l`         | Linux armv7         |
  | `armv6`          | Linux armv6         |
  | `k8`             | Linux x86_64        |
  | `x86_64`         | Linux x86_64        |
  | `riscv64`        | Linux riscv64       |
  | `darwin_arm64`   | macOS Apple Silicon |
  | `darwin_x86_64`  | macOS x86_64        |


## Installation

Add `tflite_beam` to your list of dependencies in `rebar.config`:

```erlang
{deps, [
  {tflite_beam, "1.2.0"}
]}
```

1.2.0 builds the runtime from LiteRT 2.4.0, adds `runtime_abi_version/0`,
`last_inference_duration/1`, `delegation_metrics/1`, new LiteRT 2.4.0 backend
options (`arm_vulkan_ml`, `compiler`, `runtime`, `samsung`, `webnn`, plus new
`gpu` and `qualcomm` settings), `conv3d_transpose` /
`local_response_normalization` graph options, and `ccache` support. External
delegate plugins must be built against LiteRT 2.4.0.

1.1.0 builds the runtime from LiteRT 2.3.0 and adds acceleration queries,
inference metrics options, backend settings and experimental graph operations.

1.1.1 fixes isolated model startup when EPMD is not already running.

The 1.x line builds the runtime from LiteRT rather than from TensorFlow. The 0.3
line is the last one built from TensorFlow itself:

```erlang
{deps, [
  {tflite_beam, "0.3.12"}
]}
```

`~> 0.3` will not reach it, which is deliberate: a two part 0.x requirement means
everything below 1.0.0, so releasing this work as 0.4.0 would have moved every
existing user onto a different upstream without their asking. Nothing in the
Erlang API was removed or renamed on the way, and the precompiled binaries ask
for exactly the glibc they asked for in 0.3.12.

Three things behave differently, each turning something silent into something you
can see. A tensor handle stops working once `allocate_tensors/1`, a resize or a
second `build/2` has moved what it points at, instead of reading memory that has
been given to something else; fetch it again afterwards. Writing to a tensor takes
exactly its size, where a short binary used to be written as far as it went and
reported as success, leaving the rest of the tensor holding whatever was there
before. And `tflite_version/0` now answers LiteRT's version rather than
TensorFlow's, which matters if you load a delegate plugin: it has to be built from
the same release, and the two version lines are not comparable, so LiteRT's 2.5.0
is newer than TensorFlow's 2.21.0 rather than older.

Documentation is published on [HexDocs](https://hexdocs.pm/tflite_beam).

### What the precompiled binaries need

Installing pulls a precompiled shared object rather than building one, so what
matters is what that object was linked against, not what your machine could
compile. These have held since v0.3.12:

| Target | Needs |
| --- | --- |
| `x86_64-linux-gnu` | glibc 2.29 (Ubuntu 20.04, Debian 11) |
| `armv7l-linux-gnueabihf` | glibc 2.29 (Raspberry Pi OS Bullseye) |
| `aarch64-linux-gnu` | glibc 2.34 (Ubuntu 22.04, Debian 12) |
| `armv6-linux-gnueabihf` | glibc 2.38 (Debian 13, or a Nerves system) |
| `riscv64-linux-gnu` | glibc 2.38 (Debian 13, or a Nerves system) |
| `aarch64-apple-darwin` | macOS 15 |
| `x86_64-apple-darwin` | macOS 15 |

The figure is a floor, not a pin: anything newer works. Check yours with
`ldd --version`, or read it off a downloaded object with
`readelf -V priv/tflite_beam.so | grep -o 'GLIBC_[0-9.]*' | sort -uV | tail -1`.

`armv6` and `riscv64` sit higher than the rest because they are built with the
Nerves toolchains, which carry their own glibc. That suits a Nerves system, which
ships a matching one. It does not suit Raspberry Pi OS Bookworm, which has 2.36,
so on that combination build from source:

```
export TFLITE_BEAM_PREFER_PRECOMPILED=false
```

## Tests

```shell
rebar3 ct
```

The model fixtures live in `test/models/`, so the suite needs no network and runs
against a precompiled install as well as a build from source.

## Releasing

The precompiled tarballs only exist once the `v*` tag has been pushed and the
precompile matrix has finished, and the manifest that verifies them has to be
inside the published package -- so it is generated in between:

```shell
git tag -a vX.Y.Z -m "vX.Y.Z" && git push origin vX.Y.Z   # matrix builds 12 tarballs
scripts/generate_checksums.sh X.Y.Z                        # writes checksum.term
rebar3 hex publish
```

Twelve, not seven: every target ships a plain tarball, and the five whose
platform can run LiteRT ship a second one with its API compiled in, chosen at
install time by `TFLITE_BEAM_ENABLE_LITERT_API`. armv6 and armv7l have no LiteRT
variant, because they build with XNNPACK off and LiteRT's CPU accelerator is
XNNPACK.

`checksum.term` is not tracked in git and does not need to be: it is packaged from
the working directory, and the tarballs it lists do not exist until the tag has
been built -- so a tracked copy would always be one release out of date.

Skipping the middle step publishes a package that cannot check what it downloads,
which it says out loud on install rather than doing quietly.

## Upstream Dependencies

- [cocoa-xu/libedgetpu](https://github.com/cocoa-xu/libedgetpu)
