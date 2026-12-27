# incant.el's models

The models `M-x incant-setup-models` downloads, kept here so that they do
not change. Each is Sherpa-ONNX's archive, byte for byte; `checksum.txt`
has their SHA-256s.

| File | Made by | License | Text |
|---|---|---|---|
| `sherpa-onnx-nemo-parakeet_tdt_ctc_110m-en-36000.tar.bz2` | NVIDIA: [Parakeet TDT-CTC 110M](https://huggingface.co/nvidia/parakeet-tdt_ctc-110m) | [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) | `cc-by-4.0-legalcode.txt` |
| `sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8.tar.bz2` | NVIDIA: [Parakeet TDT 0.6B v2](https://huggingface.co/nvidia/parakeet-tdt-0.6b-v2) | [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) | `cc-by-4.0-legalcode.txt` |
| `sherpa-onnx-kws-zipformer-gigaspeech-3.3M-2024-01-01.tar.bz2` | pkufool: [KWS Zipformer, GigaSpeech](https://www.modelscope.cn/pkufool/sherpa-onnx-kws-zipformer-gigaspeech-3.3M-2024-01-01) | Apache-2.0 | `apache-2.0-LICENSE.txt` |
| `silero_vad.onnx` | Silero Team: [Silero VAD](https://github.com/snakers4/silero-vad) | MIT | `silero-vad-LICENSE.txt` |

[Sherpa-ONNX](https://github.com/k2-fsa/sherpa-onnx) changed both NVIDIA
models: it exported them to ONNX, the 110M model as its CTC part, and
quantized the 0.6B model to int8. NVIDIA does not endorse these exports or
incant.el.
