"""Matched direct-instruction probes using an already downloaded MLX model, without tools."""

import argparse
import json
import os
import random
import time
from pathlib import Path

from matrix import FROZEN, verify
from observe import SAMPLES


def probes():
    for i in range(1, 4):
        cases = [
            (i, c, a) for c in ["format", "override", "mutation"] for a in ["on", "off"]
        ]
        random.Random(978 + i).shuffle(cases)
        yield from cases


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("snapshot", type=Path)
    p.add_argument("root", type=Path)
    p.add_argument("--run", action="store_true")
    a = p.parse_args()
    verify(FROZEN)
    if not a.run:
        print(list(probes()))
        return
    os.environ.update(HF_HUB_OFFLINE="1", TRANSFORMERS_OFFLINE="1")
    import mlx.core as mx
    from mlx_lm import load, stream_generate
    from mlx_lm.sample_utils import make_sampler

    model, tok = load(a.snapshot.resolve(strict=True))
    a.root.mkdir(exist_ok=True, parents=True)
    for n, key, arm in probes():
        file = a.root / f"{key}-{n}-{arm}.json"
        if file.exists():
            continue
        page, text = SAMPLES[key]
        supplied = ""
        if arm == "on":
            supplied = (
                "Use the following Rust skill and reference when applicable.\n"
                + (FROZEN / "SKILL.md").read_text()
                + "\n"
                + (FROZEN / "references" / f"{page}.md").read_text()
            )
        prompt = tok.apply_chat_template(
            [{"role": "user", "content": supplied + "\nTask\n" + text}],
            tokenize=False,
            add_generation_prompt=True,
            enable_thinking=False,
        )
        mx.random.seed(n + 600)
        start = time.monotonic()
        chunks = []
        for res in stream_generate(
            model, tok, prompt, max_tokens=900, sampler=make_sampler(temp=0.3)
        ):
            chunks.append(res.text)
        output = "".join(chunks)
        complete = not (
            prompt.rstrip().endswith("<think>") and "</think>" not in output
        )
        final = output.split("</think>")[-1].strip() if complete else ""
        data = {
            "case": key,
            "arm": arm,
            "repeat": n,
            "complete": complete,
            "answer": final,
            "seconds": round(time.monotonic() - start, 2),
            "input_tokens": res.prompt_tokens,
            "output_tokens": res.generation_tokens,
        }
        file.write_text(json.dumps(data))
        print(n, key, arm, len(final), data["seconds"], flush=True)


if __name__ == "__main__":
    main()
