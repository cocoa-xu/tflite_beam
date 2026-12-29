# What of LiteRT's C API this binds, and what it does not

LiteRT 2.5.0 publishes 29 headers under `litert/c` (plus 13 under `litert/c/options`). This is which of them
tflite_beam reaches, and for the rest, the reason it does not. It exists so the
next person asking "did we miss something" gets an answer rather than a survey.

Everything here is behind `TFLITE_BEAM_ENABLE_LITERT_API=ON`.

## Bound

| header | reached through |
|---|---|
| `litert_common.h` | status strings, accelerator, error-reporter and precision enums |
| `litert_environment.h`, `litert_environment_options.h` | `tflite_beam_litert_compiled_model:environment/1` (plugin search path) and `runtime_abi_version/0` |
| `litert_model.h` | signature listing, experimental graph inspection and serialization |
| `litert_builder.h`, `litert_op_options.h` | experimental OneHot, SplitV, Conv3dTranspose and StableHLO composite option rewrites, plus LocalResponseNormalization option inspection |
| `litert_options.h`, `litert_opaque_options.h` | accelerator selection, and the TOML payloads that carry precision, profiling and backend settings |
| `options/litert_{cpu,gpu,apple_coreai,arm_vulkan_ml,compiler,runtime,samsung,webnn,intel_openvino,google_tensor,mediatek,qualcomm}_options.h` | typed backend settings, native serialization, compile-time input shape overrides, runtime options, weight sharing and CPU weight caches through `backend_options` |
| `litert_compiled_model.h` | `new/3`, `run/2`, `fully_accelerated/1`, `non_cpu_fully_accelerated/1`, `last_inference_duration/1`, `delegation_metrics/1`, `io_sizes/1` |
| `litert_profiler.h`, `litert_profiler_event.h` | `profile/1,2`, `pending_events/1`, `summarise_profile/1`, `reset_profile/1` |
| `litert_metrics.h` | `run_with_metrics/2,3`, which brackets inference and uses `LiteRtAppendMetric` for optional host timing and extra metrics |
| `litert_tensor_buffer.h`, `litert_tensor_buffer_requirements.h`, `litert_tensor_buffer_types.h` | managed buffers, allocated by LiteRT from each tensor's requirements, which need not be host memory |
| `litert_platform_support.h` | `platform_support/0` |
| `litert_layout.h`, `litert_model_types.h`, `litert_any.h` | types the above pass around |

## Not bound, and why

**`litert_event.h`** builds events out of sync fence descriptors, OpenCL events
and EGL fences, for running a model without waiting for it. Every buffer here is
copied in and out synchronously inside one call, so there is nothing to wait on
that a `gen_server:call/3` does not already cover. It becomes worth binding if buffers
ever stay resident on a device between calls, and not before.

Most of **`litert_op_options.h`** remains unbound. Graph inspection reports
connectivity for every operator and options for OneHot, SplitV, Conv3dTranspose,
LocalResponseNormalization and StableHLO composite. The builder functions for
OneHot, SplitV, Conv3dTranspose and StableHLO composite are bound through
`tflite_beam_litert_model:rewrite/3` (LiteRT 2.5.0 exposes no builder for
LocalResponseNormalization). It operates on a private model and returns a
serialized binary. LiteRT exposes no public standalone builder creation or
commit API, so the binding uses the pinned runtime's internal builder and
serializer. It preserves the graph's topology and is experimental. Pattern-driver
helpers added in LiteRT 2.5.0 (`LiteRtBuilderSetOpInput`,
`LiteRtBuilderIsSubgraphOutput`, and `LiteRtGetTensorSubgraph`) exist for
topology-changing compiler plugin passes and are not exposed here.

**`litert_custom_op_kernel.h`**, **`litert_op_resolver.h`**, and the
`kLiteRtEnvOptionTagMlDriftCustomOpRegistry` environment option let custom
operators or op resolvers be implemented in the host language (or registered
via a source-built C++ ML Drift registry). On the BEAM that
means calling back into Erlang from inside an inference or compilation, on a
dirty scheduler. That is a design with real hazards and no demand yet.

**`litert_gl_types.h`, `litert_opencl_types.h`, `litert_webgpu_types.h`,
`litert_custom_tensor_buffer.h`** (together with external Vulkan environment
handle tags and `LiteRtCompiledModel{Register,Unregister}TensorBuffer`) describe
device-resident buffers and foreign GPU handles. Same reason as `litert_event.h`:
nothing here holds one.

**`litert_event_type.h`, `litert_op_code.h`** are enumerations used by the
above.

**`LrtAddCompilerOptionsShapeSpecializationInputShape`**, new in LiteRT 2.5.0,
is meant to derive a new static signature from an existing one. In that release
the option is parsed and then dropped: nothing outside upstream's tests calls
`BuildSubgraphsWithSpecializedShapes`, so a compiled model never gains the new
signature, and a source signature that does not exist is accepted without a word.
Binding it would offer a setting that does nothing. When upstream wires it up,
`new/3` also has to change, because it resolves a signature key against the
model file, where a derived signature does not appear.

**`litert_profiler_types.h`** defines native tracing callbacks. The binding
reads recorded profiling events synchronously and does not install callbacks.

## Cancellation, and why there is no timeout on a run

`litert_compiled_model.h` offers `LiteRtSetCompiledModelCancellationFunction`,
and it looks like the answer to an inference that never returns: a NIF cannot be
interrupted from Erlang, so a run that hangs holds a dirty scheduler, the calling
process and the model for the life of the VM.

It was built and measured, and it is not the answer. TFLite consults the callback
once before each node of the execution plan (`tflite/core/subgraph.cc:1761`), and
an accelerator that takes the whole graph leaves one node. Counted through an
instrumented callback: `multi_add.bin`, `add.bin` and `conv3d_huge_im2col.bin`
each consult it exactly **twice per inference**, whatever their size, and
`conv3d_huge_im2col.bin` runs for 709ms between those two points. A one
millisecond deadline does not stop it.

So the deadline can only be observed at the very start of a run. Shipping a
`run/3` whose timeout does not time out would be worse than not shipping one,
because a caller would rely on it, so there is no timeout on the direct API. The
server's `run/3` timeout is a `gen_server:call/3` timeout and says so: it ends
the wait, not the work.

Containing a hung or crashing inference needs the model in a separate OS process
that can be killed. That is a change to what this library is, not a flag, and it
would apply to `tflite_beam_interpreter` just as much.

## The one thing worth rechecking on an upstream bump

Accelerator metrics depend on two optional entries of `LiteRtAcceleratorDef`.
LiteRT 2.5.0's ML Drift GPU implementation supplies
`gpu_intermediate_memory_bytes` and `gpu_constant_memory_bytes` when its backend
can measure them. Other plugins may still supply none. The binding preserves
their names and values, and appends optional host timing and caller metrics
after them. New accelerator counters need no additional Erlang API.
