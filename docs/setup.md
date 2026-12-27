# Using a model from Emacs

[Quick start](../README.md#connect-a-model) · [llm-kit installation](https://github.com/magilegis/llm-kit#install) · [Provider settings](https://github.com/magilegis/llm-kit/blob/v0.3.3.1/CONFIG.md)

## Emacs cannot find llmkit

Evaluate `(executable-find "llmkit")` with `M-:`. If it returns `nil`, run
`command -v llmkit` in the shell where you installed the helper. In Emacs,
use the absolute path it printed in the following form, then run
`M-x magic-setup` again. This works even if a GUI session started with a
different PATH.

```elisp
(setq magic-setup-llmkit-command '("/absolute/path/to/llmkit" "stdio"))
```

With a virtual environment you can instead start Emacs from an activated shell.
To reconnect with saved settings in a subsequent session, run `M-x magic-connect`.

## I have a local model

Start the local server. Choose a local model in setup. Supply its OpenAI-compatible
base URL ending in `/v1` and the model ID exactly as served, including any tag
such as `:32b`. The endpoint has a separate name. Choose that binding for
`generation`. A catalog entry alone does not establish that the server is running.

## How can I tell whether it works?

Use `M-x magic-try` for local request preparation. To make a real call, review
the text, press `C-c C-c` and confirm. A timeout can occur after the provider
receives the request. Inspect the trace before retrying.

## Configuration reference

On a fresh configuration `M-x magic-setup` offers a guided first-run
choice: an existing provider, a local llama.cpp/Ollama/LM Studio endpoint, a
supported subscription/sign-in provider (OpenAI Codex, xAI Grok, Google
Antigravity CLI, Anthropic Claude Pro/Max, OpenRouter, Google AI Ultra, GitHub
Copilot, Z.ai GLM Coding Plan, Kimi Code Global/China, or Cursor/Devin/Kiro
onboarding), an API-key provider (DeepSeek, Gemini, OpenRouter, Z.ai/GLM,
Baidu Qianfan, SiliconFlow, StepFun, Xiaomi MiMo, MiniMax Token Plan, Alibaba
Coding/Token Plans, Qwen Portal, Tencent Hunyuan, ByteDance Volcengine Ark
(Doubao), ZenMux, and others), a custom endpoint, or inspection without
inference. Cursor, Devin and Kiro currently expose sign-in/credential
onboarding; their native inference protocols are not yet implemented in
llm-kit. Opening setup is passive: it does not infer,
start login, refresh tokens, consume credits, or modify another application's
credential store.

The local `llmkit stdio` helper runs as a private Emacs child process; no
listening port or separately managed llm-kit server is required. Credentials
and login flows belong to llm-kit (environment variables or its private
`~/.llmkit/credentials.json`). The MagicELISP configuration stores only tier
overrides.

Model browsing uses ordinary Emacs completion (including Vertico and Consult)
and distinguishes catalogued models from usable, verified, authentication
required, quota exhausted, unavailable and failed models. The tier editor
presents `generation`, `decision`, `summarize` (inheritance/alias), `local`
(private/local) and `expensive` (disabled fallback) slots while allowing
arbitrary tier names, ordered candidates, aliases, fall-through inheritance and
explicit disable overrides. Local model ids such as `qwen:32b:local` are stored
as structured endpoint/model bindings, so colons are never split ambiguously.

After the first setup, `M-x magic-connect` reloads saved configuration;
`M-x magic-list-models` and `M-x magic-browse-models` inspect availability;
`M-x magic-configure-tiers` edits overrides; `M-x magic-check-configuration`
diagnoses mappings without inference. In the setup buffer, `r` prepares a real
`magic-ask` Atom, shows the prepared request, and after confirmation sends it
once and shows the response and receipt. `o` shows account/credential slots,
`Q` shows usage/quota windows, and `x` logs out of llm-kit-owned credentials
while preserving external CLI/app stores.
