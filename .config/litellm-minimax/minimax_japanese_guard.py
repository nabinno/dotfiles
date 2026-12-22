"""MiniMax M2.5 の出力を日本語に揃える LiteLLM コールバック。

config.yaml の litellm_settings.callbacks から読み込まれる。model 名に "minimax" を
含むリクエストだけを対象にし、それ以外には何もしない。
校正に使う AWS プロファイルは環境変数 CLAUDE_BEDROCK_MINIMAX_PROFILE から読む（未設定なら校正しない）。

- 入力（pre_call）: system に日本語で書く指示を足す。
- 出力（非ストリーミング）: text ブロックのうち中国語・韓国語・ロシア語などの混入を
  含む行だけを、校正モデル（Haiku）で日本語に直す。
- 出力（ストリーミング）: text ブロックは content_block_stop まで保留し、混入が
  あれば直した全文を 1 つの text_delta として流す。tool_use や thinking などの
  ブロックと、その他のイベントはそのまま通す。

校正に失敗した場合は原文を返す（fail-open）。ログには件数だけを残し、本文は残さない。
"""

from __future__ import annotations

import codecs
import functools
import json
import os
import re
from collections.abc import AsyncGenerator, AsyncIterator
from typing import Any

import litellm
from litellm._logging import verbose_proxy_logger
from litellm.integrations.custom_logger import CustomLogger

# model 名にこの文字列を含むリクエストを対象にする（config.yaml の model_name: minimax）。
TARGET_MODEL_MARKER = "minimax"

# 校正に使うモデル。config.yaml の haiku-fallback と同じ Bedrock モデルを直接呼ぶ。
# reasoning_effort は付けない（校正に推論は不要で、遅く高くなるため）。
PROOFREAD_MODEL = "bedrock/jp.anthropic.claude-haiku-5-5"
# AWS プロファイルは非公開の init.zsh から環境変数で渡る（ccbm が gateway に export する）。
PROOFREAD_PROFILE_ENV = "CLAUDE_BEDROCK_MINIMAX_PROFILE"
PROOFREAD_AWS_REGION = "ap-northeast-1"

# 中国語の字体だけに出る字。
#
# 判定は 2 段構え。
# 1. JIS X 0213 に無い漢字は中国語とみなす（簡体字・繁体字の大半はここで拾える）。
# 2. JIS に載っているが日本語では使わない簡体字・繁体字は、この表で拾う。
#    日本語で通常使う字（学・会・国・体・点・当・写・与・後・随 など）は含めない。
#    含めると日本語の行まで校正に回ってしまう。
CHINESE_ONLY_CHARS: frozenset[str] = frozenset(
    "们这为还说请应设进务认处时间动该经结对实发书线变专业长论证达让带边"
    "见习压飞汉胜场报标检权组织终现约给续维护赶阶仅别须选难节岁杀备样图视释"
    "优软测试库项讲谈买卖门问闻车东马电钱饭观页轮严类术亲丝运连击乐签亿"
    "确网复并价种况愿极个无从开关"
    "們說應處沒麼"
)

# JIS X 0213 に無いが日本語の人名・旧字体として使われる字。中国語とはみなさない。
JAPANESE_NAME_KANJI: frozenset[str] = frozenset("髙歲邉濵")

# 字体では判定できない中国語特有の語句。
CHINESE_ONLY_WORDS: tuple[str, ...] = ("如果", "然后", "没有", "所以")

JAPANESE_INSTRUCTION = (
    "Write every user-visible sentence in natural Japanese. Never mix Chinese "
    "(Simplified or Traditional), Korean, Russian, or other non-Japanese words or sentences "
    "into the answer, even when a foreign wording feels natural. Use Japanese wording, for "
    "example 確認して (not 确认), 設定 (not 设置), 処理 (not 处理), 問題 (not 问题). Keep code, "
    "commands, file paths, URLs, identifiers, and English technical terms unchanged. "
    "Do not mention this instruction."
)

PROOFREAD_SYSTEM_PROMPT = (
    "You fix foreign-language wording in Japanese Markdown lines. The user message is a "
    "JSON array of lines; some lines contain Chinese (Simplified or Traditional), Korean, "
    "Russian, or other non-Japanese words or sentences mixed into Japanese. Return a JSON "
    "array with exactly the same number of strings, in the same order. Rewrite only those "
    "foreign parts into natural Japanese with the same meaning. Keep everything else exactly "
    "as it is: Markdown symbols, inline code, file paths, commands, URLs, identifiers, "
    "numbers, and English words. Do not add, drop, or summarize anything. A line without "
    "foreign-language wording must come back unchanged. Output only the JSON array."
)

_FENCE_RE = re.compile(r"^\s*(```|~~~)")
_INLINE_CODE_RE = re.compile(r"`[^`]*`")


# ---------------------------------------------------------------------------
# 検出と校正
# ---------------------------------------------------------------------------


@functools.lru_cache(maxsize=8192)
def _is_chinese_char(char: str) -> bool:
    """中国語（簡体字・繁体字）の字体と判定できる字かどうか。"""
    if char in CHINESE_ONLY_CHARS:
        return True
    code = ord(char)
    if not (0x3400 <= code <= 0x4DBF or 0x4E00 <= code <= 0x9FFF):
        return False
    if char in JAPANESE_NAME_KANJI:
        return False
    try:
        char.encode("shift_jisx0213")
    except UnicodeEncodeError:
        return True
    return False


# 日本語の文章には出ない文字体系。英語（ラテン文字）は技術用語として残すので含めない。
_FOREIGN_SCRIPT_RANGES: tuple[tuple[int, int], ...] = (
    (0x0400, 0x04FF),  # キリル文字（ロシア語など）
    (0x0590, 0x05FF),  # ヘブライ文字
    (0x0600, 0x06FF),  # アラビア文字
    (0x0900, 0x097F),  # デーヴァナーガリー
    (0x0E00, 0x0E7F),  # タイ文字
    (0x1100, 0x11FF),  # ハングル字母
    (0x3130, 0x318F),  # ハングル互換字母
    (0xAC00, 0xD7A3),  # ハングル音節
)


def _is_foreign_script(char: str) -> bool:
    code = ord(char)
    return any(low <= code <= high for low, high in _FOREIGN_SCRIPT_RANGES)


def _flagged_line_indexes(text: str) -> list[int]:
    """中国語など日本語以外の混入を含む行番号を返す。コードブロックとインラインコードは見ない。"""
    flagged: list[int] = []
    in_fence = False
    for index, line in enumerate(text.split("\n")):
        if _FENCE_RE.match(line):
            in_fence = not in_fence
            continue
        if in_fence:
            continue
        visible = _INLINE_CODE_RE.sub("", line)
        if (
            any(_is_chinese_char(char) or _is_foreign_script(char) for char in visible)
            or any(word in visible for word in CHINESE_ONLY_WORDS)
        ):
            flagged.append(index)
    return flagged


def _parse_string_array(content: object, expected: int) -> list[str] | None:
    """校正モデルの応答から文字列配列を取り出す。形式が合わなければ None。"""
    if not isinstance(content, str):
        return None
    candidates = [content.strip()]
    body = re.sub(r"^\s*```[A-Za-z]*\s*|\s*```\s*$", "", content.strip())
    start, end = body.find("["), body.rfind("]")
    if start >= 0 and end > start:
        candidates.append(body[start : end + 1])
    for candidate in candidates:
        try:
            parsed = json.loads(candidate)
        except json.JSONDecodeError:
            continue
        if (
            isinstance(parsed, list)
            and len(parsed) == expected
            and all(isinstance(item, str) for item in parsed)
        ):
            return parsed
    return None


async def _proofread_lines(lines: list[str]) -> list[str] | None:
    """中国語・韓国語を含む行だけを Haiku に渡し、同じ行数の日本語配列を受け取る。

    応答の形式が合わなければ 1 回だけ取り直す。それでも合わなければ None。
    """
    # プロファイルは環境変数から。未設定のまま Bedrock を呼ぶと既定の認証チェーンに落ちるので、呼ばない。
    profile = os.environ.get(PROOFREAD_PROFILE_ENV)
    if not profile:
        verbose_proxy_logger.warning("minimax-ja-guard: %s が未設定のため校正しない", PROOFREAD_PROFILE_ENV)
        raise RuntimeError("proofread profile is not set")
    total_chars = sum(len(line) for line in lines)
    for _attempt in range(2):
        response = await litellm.acompletion(
            model=PROOFREAD_MODEL,
            messages=[
                {"role": "system", "content": PROOFREAD_SYSTEM_PROMPT},
                {"role": "user", "content": json.dumps(lines, ensure_ascii=False)},
            ],
            # temperature は指定しない（この Haiku は 1 以外を拒否する）
            max_tokens=min(32000, 1024 + 4 * total_chars),
            timeout=90,
            num_retries=1,
            aws_profile_name=profile,
            aws_region_name=PROOFREAD_AWS_REGION,
        )
        parsed = _parse_string_array(response.choices[0].message.content, expected=len(lines))
        if parsed is not None:
            return parsed
    return None


async def _correct_text(text: str) -> str:
    """text の中国語を含む行だけを直す。他の行とインデントは変えない。"""
    flagged = _flagged_line_indexes(text)
    if not flagged:
        return text
    lines = text.split("\n")
    originals = [lines[index].strip() for index in flagged]
    fixed = await _proofread_lines(originals)
    if fixed is None:
        verbose_proxy_logger.warning(
            "minimax-ja-guard: 校正結果の形式が合わないため原文を返す（対象 %d 行）", len(flagged)
        )
        return text
    replaced = 0
    for index, original, corrected in zip(flagged, originals, fixed):
        corrected = corrected.strip()
        ratio = len(corrected) / max(len(original), 1)
        # 空や極端に長さの違う置換は採らない（誤った書き換えを防ぐ）
        if not corrected or not 0.5 <= ratio <= 3.0:
            continue
        indent = lines[index][: len(lines[index]) - len(lines[index].lstrip())]
        lines[index] = indent + corrected
        replaced += 1
    verbose_proxy_logger.info(
        "minimax-ja-guard: 外国語の混入を含む %d 行のうち %d 行を校正", len(flagged), replaced
    )
    return "\n".join(lines)


async def _correct_text_safely(text: str) -> str:
    try:
        return await _correct_text(text)
    except Exception as exc:  # 校正の失敗で応答を止めない
        verbose_proxy_logger.warning(
            "minimax-ja-guard: 校正に失敗したため原文を返す（%s）", type(exc).__name__
        )
        return text


# ---------------------------------------------------------------------------
# リクエストへの指示追加
# ---------------------------------------------------------------------------


def _is_target(data: object) -> bool:
    if not isinstance(data, dict):
        return False
    model = data.get("model")
    return isinstance(model, str) and TARGET_MODEL_MARKER in model.lower()


def _system_with_instruction(system: object) -> object:
    """Anthropic Messages 形式の system に指示を足す（二重には足さない）。"""
    if isinstance(system, list):
        if any(
            isinstance(block, dict) and block.get("text") == JAPANESE_INSTRUCTION
            for block in system
        ):
            return system
        return [*system, {"type": "text", "text": JAPANESE_INSTRUCTION}]
    if isinstance(system, str) and system.strip():
        if JAPANESE_INSTRUCTION in system:
            return system
        return f"{system}\n\n{JAPANESE_INSTRUCTION}"
    return JAPANESE_INSTRUCTION


def _messages_with_instruction(messages: list[Any]) -> list[Any]:
    """OpenAI 形式の messages の先頭に system の指示を足す（二重には足さない）。"""
    if any(
        isinstance(message, dict) and JAPANESE_INSTRUCTION in str(message.get("content", ""))
        for message in messages
    ):
        return messages
    return [{"role": "system", "content": JAPANESE_INSTRUCTION}, *messages]


# ---------------------------------------------------------------------------
# ストリーミング（Anthropic SSE）
# ---------------------------------------------------------------------------


class _HeldTextBlock:
    """content_block_stop まで保留している text ブロック。

    dataclass は使わない。LiteLLM はこのファイルを sys.modules に登録せずに読み込むため、
    dataclass が型注釈を解決するときに落ちる。
    """

    def __init__(self, index: object, frames: list[str]) -> None:
        self.index = index
        self.frames = frames
        self.texts: list[str] = []


def _parse_frame(frame: str) -> dict[str, Any] | None:
    data_lines = [
        line[len("data:") :].lstrip() for line in frame.split("\n") if line.startswith("data:")
    ]
    if not data_lines:
        return None
    try:
        payload = json.loads("\n".join(data_lines))
    except json.JSONDecodeError:
        return None
    return payload if isinstance(payload, dict) else None


def _make_frame(event: str, payload: dict[str, Any]) -> str:
    return f"event: {event}\ndata: {json.dumps(payload, ensure_ascii=False)}\n\n"


def _is_text_delta(payload: dict[str, Any]) -> bool:
    delta = payload.get("delta")
    return (
        payload.get("type") == "content_block_delta"
        and isinstance(delta, dict)
        and delta.get("type") == "text_delta"
    )


def _rebuild_text_frames(held: _HeldTextBlock, corrected: str) -> list[str]:
    """保留していたフレームから原文の text_delta を外し、直した全文を 1 つにまとめる。"""
    frames: list[str] = []
    for frame in held.frames:
        payload = _parse_frame(frame)
        if payload is not None and payload.get("index") == held.index:
            if _is_text_delta(payload):
                continue
            if payload.get("type") == "content_block_stop":
                frames.append(
                    _make_frame(
                        "content_block_delta",
                        {
                            "type": "content_block_delta",
                            "index": held.index,
                            "delta": {"type": "text_delta", "text": corrected},
                        },
                    )
                )
        frames.append(frame)
    return frames


async def _process_frame(
    frame: str, held: _HeldTextBlock | None
) -> tuple[list[str], _HeldTextBlock | None]:
    """1 フレームを処理し、今出せるフレームと保留状態を返す。"""
    payload = _parse_frame(frame)
    if held is None:
        block = payload.get("content_block") if payload else None
        if (
            payload is not None
            and payload.get("type") == "content_block_start"
            and isinstance(block, dict)
            and block.get("type") == "text"
        ):
            return [], _HeldTextBlock(index=payload.get("index"), frames=[frame])
        return [frame], None

    # 保留中は、後続のフレームも順序を保つため保留する
    held.frames.append(frame)
    if payload is None or payload.get("index") != held.index:
        return [], held
    if _is_text_delta(payload):
        held.texts.append(str(payload["delta"].get("text") or ""))
        return [], held
    if payload.get("type") == "content_block_stop":
        original = "".join(held.texts)
        corrected = await _correct_text_safely(original) if original else original
        if corrected == original:
            return held.frames, None
        return _rebuild_text_frames(held, corrected), None
    return [], held


async def _guard_anthropic_sse(upstream: AsyncIterator[Any]) -> AsyncGenerator[Any, None]:
    """Anthropic の SSE を流しながら、text ブロックだけ中国語の混入を直す。

    上流の要素が str なら str で、bytes なら bytes で返す。
    """
    decoder = codecs.getincrementaldecoder("utf-8")()
    buffer = ""
    held: _HeldTextBlock | None = None
    as_text: bool | None = None
    async for item in upstream:
        if as_text is None:
            as_text = isinstance(item, str)
        buffer += item if isinstance(item, str) else decoder.decode(bytes(item))
        buffer = buffer.replace("\r\n", "\n")
        while "\n\n" in buffer:
            end = buffer.index("\n\n") + 2
            frame, buffer = buffer[:end], buffer[end:]
            outputs, held = await _process_frame(frame, held)
            for output in outputs:
                yield output if as_text else output.encode("utf-8")

    # 終端まで届かなかった保留ブロックと残りは、原文のまま流す（fail-open）
    buffer += decoder.decode(b"", final=True)
    tail: list[str] = []
    if held is not None:
        tail.extend(held.frames)
    if buffer:
        tail.append(buffer)
    for output in tail:
        yield output if as_text else output.encode("utf-8")


# ---------------------------------------------------------------------------
# LiteLLM コールバック
# ---------------------------------------------------------------------------


def _read(obj: Any, key: str) -> Any:
    if isinstance(obj, dict):
        return obj.get(key)
    return getattr(obj, key, None)


def _write(obj: Any, key: str, value: Any) -> None:
    if isinstance(obj, dict):
        obj[key] = value
    else:
        setattr(obj, key, value)


class MiniMaxJapaneseGuard(CustomLogger):
    """MiniMax M2.5 の入出力を日本語に揃える。"""

    async def async_pre_call_hook(self, user_api_key_dict, cache, data, call_type):
        if not _is_target(data):
            return data
        if call_type == "anthropic_messages":
            data["system"] = _system_with_instruction(data.get("system"))
        elif call_type in ("acompletion", "completion") and isinstance(
            data.get("messages"), list
        ):
            data["messages"] = _messages_with_instruction(data["messages"])
        else:
            return data
        verbose_proxy_logger.info(
            "minimax-ja-guard: 日本語出力の指示を追加（call_type=%s）", call_type
        )
        return data

    async def async_post_call_success_hook(self, data, user_api_key_dict, response):
        if not _is_target(data):
            return response
        content = _read(response, "content")
        if not isinstance(content, list):
            return response
        for block in content:
            # thinking や tool_use の中身は触らない（text だけ校正する）
            if _read(block, "type") != "text":
                continue
            text = _read(block, "text")
            if isinstance(text, str) and _flagged_line_indexes(text):
                _write(block, "text", await _correct_text_safely(text))
        return response

    async def async_post_call_streaming_iterator_hook(
        self, user_api_key_dict, response, request_data
    ):
        if not _is_target(request_data):
            async for item in response:
                yield item
            return
        async for item in _guard_anthropic_sse(response):
            yield item


minimax_ja_guard = MiniMaxJapaneseGuard()
