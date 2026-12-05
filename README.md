# cl-minimp3

A function-by-function Common Lisp rewrite of [minimp3](https://github.com/lieff/minimp3), covering MPEG Audio Layers I, II, and III. The Lisp definitions retain upstream function names (with Lisp hyphenation) and source line references so the two implementations can be compared directly.

The goal is to decode MPEG audio from Common Lisp without depending on CFFI or a C decoder at runtime. The `cl-minimp3` ASDF system depends only on Alexandria. The separate `cl-minimp3/test` system uses CFFI and Parachute to compare the Lisp decoder against the original C implementation.

*Ported by GPT 6.2 Sol.*

## Usage

```lisp
(ql:quickload "cl-minimp3")

(let ((decoder (cl-minimp3:make-mp3dec))
      (info (cl-minimp3:make-mp3dec-file-info)))
  (let ((status (cl-minimp3:mp3dec-load
                 decoder #P"test/minimp3/vectors/l3-test46.bit" info)))
    (unless (zerop status)
      (error "minimp3 decode failed: ~D" status)))
  (cl-minimp3:mp3dec-file-info-buffer info)) ; Interleaved signed 16-bit PCM
```

The example uses a fixture from the upstream submodule. To fetch the fixtures and run the differential tests from the checkout:

```sh
git submodule update --init
```

```lisp
(ql:quickload "cl-minimp3/test")
(asdf:test-system "cl-minimp3")
```

## Performance

In-memory frame decode of the first five frames of `test/minimp3/vectors/l3-test46.bit` (2,612 bytes, 2,880 samples per channel) to interleaved signed 16-bit PCM. Linux x86-64, Intel Core i7-11700K, one pinned logical CPU. All implementations reused the decoder and PCM buffer, resetting the decoder before each pass. Input loading, startup, and compilation were excluded.

Each result is the median of five batches after three warm-up passes, reported per five-frame decode. Batches used 256 passes for C and SBCL, 32 for CCL, and 2 for ECL. The Lisp builds requested `(speed 3) (safety 1)`; the C build used `MINIMP3_NO_SIMD` and GCC `-O3 -ffp-contract=off`.

| Implementation | ms/decode | Time relative to C |
| --- | ---: | ---: |
| Original C (scalar), GCC 16.2.1 | 0.0540 | 1.00× |
| SBCL 2.6.10 | 0.1302 | 2.41× |
| CCL 1.13 | 1.3681 | 25.34× |
| ECL 26.5.5 | 50.4525 | 934.41× |

The five-frame prefix is the workload all four implementations completed under the measurement deadline. These figures describe that fixture and the scalar reference, not general decoder throughput or a comparison against SIMD-enabled C.
