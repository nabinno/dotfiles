"""minimax_japanese_guard の単体テスト。上流ストリームと校正モデルは差し替えて、オフラインで動かす。

実行（litellm が入った環境で、このディレクトリから）:
  python -m unittest discover -p "test_*.py" -v
"""

import json
import os
import unittest
from types import SimpleNamespace
from unittest import mock

import minimax_japanese_guard as guard


def sse(event, payload):
    return f"event: {event}\ndata: {json.dumps(payload, ensure_ascii=False)}\n\n"


def build_stream(text_deltas):
    """text ブロック（index 0）→ tool_use ブロック（index 1）の SSE を作る。"""
    frames = [
        sse(
            "message_start",
            {"type": "message_start", "message": {"id": "m1", "role": "assistant"}},
        ),
        sse(
            "content_block_start",
            {"type": "content_block_start", "index": 0, "content_block": {"type": "text", "text": ""}},
        ),
    ]
    for text in text_deltas:
        frames.append(
            sse(
                "content_block_delta",
                {"type": "content_block_delta", "index": 0, "delta": {"type": "text_delta", "text": text}},
            )
        )
    frames += [
        sse("content_block_stop", {"type": "content_block_stop", "index": 0}),
        sse(
            "content_block_start",
            {
                "type": "content_block_start",
                "index": 1,
                "content_block": {"type": "tool_use", "id": "t1", "name": "Bash", "input": {}},
            },
        ),
        sse(
            "content_block_delta",
            {
                "type": "content_block_delta",
                "index": 1,
                "delta": {"type": "input_json_delta", "partial_json": '{"command": "echo 设置"}'},
            },
        ),
        sse("content_block_stop", {"type": "content_block_stop", "index": 1}),
        sse("message_delta", {"type": "message_delta", "delta": {"stop_reason": "tool_use"}}),
        sse("message_stop", {"type": "message_stop"}),
    ]
    return "".join(frames).encode("utf-8")


def parse_sse(raw):
    """バイト列を (event, payload) の配列に戻す。"""
    events = []
    for block in raw.decode("utf-8").split("\n\n"):
        if not block.strip():
            continue
        event = None
        data_lines = []
        for line in block.split("\n"):
            if line.startswith("event:"):
                event = line[len("event:") :].strip()
            elif line.startswith("data:"):
                data_lines.append(line[len("data:") :].lstrip())
        events.append((event, json.loads("\n".join(data_lines))))
    return events


def fake_proofreader(mapping, calls=None):
    async def _fake(lines):
        if calls is not None:
            calls.append(list(lines))
        return [mapping.get(line, line) for line in lines]

    return _fake


async def run_stream(raw, chunk_size=0, model="minimax", items_as_str=False):
    async def upstream():
        step = chunk_size or len(raw) or 1
        for start in range(0, len(raw), step):
            piece = raw[start : start + step]
            yield piece.decode("utf-8") if items_as_str else piece

    out = []
    hook = guard.minimax_ja_guard.async_post_call_streaming_iterator_hook(
        user_api_key_dict=None,
        response=upstream(),
        request_data={"model": model},
    )
    async for item in hook:
        out.append(item)
    return out


def joined(items):
    return b"".join(item if isinstance(item, bytes) else item.encode("utf-8") for item in items)


class DetectionTest(unittest.TestCase):
    def test_chinese_line_is_flagged(self):
        self.assertEqual(guard._flagged_line_indexes("見出し\n设置已完成。\n次へ"), [1])

    def test_japanese_text_with_shared_kanji_is_not_flagged(self):
        text = "学会では国の体制や点数を当然、写真付きで与える。\n設定を確認して、問題がなければ処理を続けてください。"
        self.assertEqual(guard._flagged_line_indexes(text), [])

    def test_fenced_code_is_skipped(self):
        text = "説明\n```python\n# 设置\nprint('设置')\n```\n以上"
        self.assertEqual(guard._flagged_line_indexes(text), [])

    def test_inline_code_is_skipped_but_outside_text_is_checked(self):
        self.assertEqual(guard._flagged_line_indexes("`设置`を確認"), [])
        self.assertEqual(guard._flagged_line_indexes("`x` 设置"), [0])

    def test_simplified_char_outside_manual_list_is_flagged_by_jis_rule(self):
        # 简・单 は手書きの表に無いが、JIS X 0213 に無いので拾える
        self.assertEqual(guard._flagged_line_indexes("- 简单で高速"), [0])

    def test_simplified_char_that_is_in_jis_is_caught_by_the_manual_list(self):
        # 确 は JIS X 0213 にあるので表で拾う
        self.assertEqual(guard._flagged_line_indexes("確認ではなく确认してください"), [0])

    def test_japanese_name_kanji_is_not_flagged(self):
        self.assertEqual(guard._flagged_line_indexes("髙橋さんに確認をお願いします"), [])

    def test_hangul_is_flagged_outside_code(self):
        self.assertEqual(guard._flagged_line_indexes("易しい거나単純な例"), [0])
        self.assertEqual(guard._flagged_line_indexes("`거나` は変えない"), [])

    def test_cyrillic_is_flagged_but_english_is_not(self):
        self.assertEqual(guard._flagged_line_indexes("では инструмент get_weather を使用"), [0])
        self.assertEqual(guard._flagged_line_indexes("get_weather ツールを使う（Bash, API）"), [])

    def test_chinese_only_words_are_flagged(self):
        self.assertEqual(guard._flagged_line_indexes("然后確認してください"), [0])
        self.assertEqual(guard._flagged_line_indexes("如果失敗したら中止"), [0])


class CorrectionTest(unittest.IsolatedAsyncioTestCase):
    async def test_only_flagged_lines_change_and_indent_is_kept(self):
        calls = []
        text = "## 結果\n  - 设置完成\n次は確認してください。"
        with mock.patch.object(
            guard, "_proofread_lines", fake_proofreader({"- 设置完成": "- 設定完了"}, calls)
        ):
            result = await guard._correct_text(text)
        self.assertEqual(result, "## 結果\n  - 設定完了\n次は確認してください。")
        self.assertEqual(calls, [["- 设置完成"]])

    async def test_malformed_proofread_result_keeps_original(self):
        async def bad(lines):
            return None

        text = "设置已完成。"
        with mock.patch.object(guard, "_proofread_lines", bad):
            self.assertEqual(await guard._correct_text(text), text)

    async def test_empty_replacement_is_rejected(self):
        async def empty(lines):
            return ["" for _ in lines]

        text = "设置已完成。"
        with mock.patch.object(guard, "_proofread_lines", empty):
            self.assertEqual(await guard._correct_text(text), text)

    async def test_proofread_exception_fails_open(self):
        async def boom(lines):
            raise RuntimeError("upstream down")

        text = "设置已完成。"
        with mock.patch.object(guard, "_proofread_lines", boom):
            self.assertEqual(await guard._correct_text_safely(text), text)

    async def test_no_proofread_call_without_chinese(self):
        calls = []
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader({}, calls)):
            self.assertEqual(await guard._correct_text("設定を確認してください。"), "設定を確認してください。")
        self.assertEqual(calls, [])


class ProofreadParsingTest(unittest.IsolatedAsyncioTestCase):
    def setUp(self):
        patcher = mock.patch.dict(os.environ, {guard.PROOFREAD_PROFILE_ENV: "test-profile"})
        patcher.start()
        self.addCleanup(patcher.stop)

    @staticmethod
    def fake_response(content):
        return SimpleNamespace(choices=[SimpleNamespace(message=SimpleNamespace(content=content))])

    async def test_parses_fenced_json_array(self):
        response = self.fake_response('```json\n["設定が完了しました。"]\n```')
        with mock.patch.object(guard.litellm, "acompletion", new=mock.AsyncMock(return_value=response)) as call:
            self.assertEqual(await guard._proofread_lines(["设置已完成。"]), ["設定が完了しました。"])
        kwargs = call.call_args.kwargs
        self.assertEqual(kwargs["model"], guard.PROOFREAD_MODEL)
        self.assertEqual(kwargs["aws_profile_name"], "test-profile")
        self.assertNotIn("reasoning_effort", kwargs)

    async def test_length_mismatch_returns_none(self):
        response = self.fake_response('["a", "b"]')
        with mock.patch.object(guard.litellm, "acompletion", new=mock.AsyncMock(return_value=response)):
            self.assertIsNone(await guard._proofread_lines(["设置"]))

    async def test_non_json_returns_none_after_one_retry(self):
        response = self.fake_response("設定が完了しました。")
        acompletion = mock.AsyncMock(return_value=response)
        with mock.patch.object(guard.litellm, "acompletion", new=acompletion):
            self.assertIsNone(await guard._proofread_lines(["设置"]))
        self.assertEqual(acompletion.await_count, 2)

    async def test_malformed_first_reply_is_retried_once(self):
        bad = self.fake_response('["a", "b"]')
        good = self.fake_response('["設定を確認しました。"]')
        acompletion = mock.AsyncMock(side_effect=[bad, good])
        with mock.patch.object(guard.litellm, "acompletion", new=acompletion):
            self.assertEqual(await guard._proofread_lines(["设置"]), ["設定を確認しました。"])
        self.assertEqual(acompletion.await_count, 2)

    async def test_missing_profile_never_calls_bedrock(self):
        acompletion = mock.AsyncMock()
        with mock.patch.object(guard.litellm, "acompletion", new=acompletion):
            with mock.patch.dict(os.environ):
                os.environ.pop(guard.PROOFREAD_PROFILE_ENV, None)
                with self.assertRaises(RuntimeError):
                    await guard._proofread_lines(["设置"])
        acompletion.assert_not_awaited()

    def test_array_with_leading_prose_is_parsed(self):
        content = 'はい、校正結果です。\n["設定が完了しました。"]'
        self.assertEqual(guard._parse_string_array(content, expected=1), ["設定が完了しました。"])


class PreCallTest(unittest.IsolatedAsyncioTestCase):
    async def hook(self, data, call_type):
        return await guard.minimax_ja_guard.async_pre_call_hook(None, None, data, call_type)

    async def test_anthropic_system_is_added_when_missing(self):
        data = await self.hook({"model": "minimax"}, "anthropic_messages")
        self.assertEqual(data["system"], guard.JAPANESE_INSTRUCTION)

    async def test_anthropic_string_system_is_extended(self):
        data = await self.hook({"model": "minimax", "system": "You are helpful."}, "anthropic_messages")
        self.assertTrue(data["system"].startswith("You are helpful."))
        self.assertIn(guard.JAPANESE_INSTRUCTION, data["system"])

    async def test_anthropic_block_system_gets_a_text_block(self):
        data = await self.hook(
            {"model": "minimax", "system": [{"type": "text", "text": "base"}]}, "anthropic_messages"
        )
        self.assertEqual(data["system"][0], {"type": "text", "text": "base"})
        self.assertEqual(data["system"][-1], {"type": "text", "text": guard.JAPANESE_INSTRUCTION})

    async def test_instruction_is_not_added_twice(self):
        data = await self.hook({"model": "minimax"}, "anthropic_messages")
        data = await self.hook(data, "anthropic_messages")
        self.assertEqual(data["system"], guard.JAPANESE_INSTRUCTION)

    async def test_openai_messages_get_a_leading_system_message(self):
        data = await self.hook(
            {"model": "minimax", "messages": [{"role": "user", "content": "hi"}]}, "acompletion"
        )
        self.assertEqual(data["messages"][0], {"role": "system", "content": guard.JAPANESE_INSTRUCTION})
        self.assertEqual(len(data["messages"]), 2)

    async def test_other_models_are_untouched(self):
        original = {"model": "haiku-fallback", "messages": [{"role": "user", "content": "hi"}]}
        data = await self.hook(json.loads(json.dumps(original)), "anthropic_messages")
        self.assertEqual(data, original)


class PostCallTest(unittest.IsolatedAsyncioTestCase):
    async def test_only_text_blocks_are_corrected(self):
        response = {
            "type": "message",
            "content": [
                {"type": "thinking", "thinking": "设置", "signature": "sig"},
                {"type": "text", "text": "设置已完成。"},
                {"type": "tool_use", "id": "t1", "name": "Bash", "input": {"command": "echo 设置"}},
            ],
        }
        with mock.patch.object(
            guard, "_proofread_lines", fake_proofreader({"设置已完成。": "設定が完了しました。"})
        ):
            result = await guard.minimax_ja_guard.async_post_call_success_hook(
                {"model": "minimax"}, None, response
            )
        self.assertEqual(result["content"][0]["thinking"], "设置")
        self.assertEqual(result["content"][1]["text"], "設定が完了しました。")
        self.assertEqual(result["content"][2]["input"], {"command": "echo 设置"})

    async def test_attribute_style_response_is_supported(self):
        response = SimpleNamespace(content=[SimpleNamespace(type="text", text="设置已完成。")])
        with mock.patch.object(
            guard, "_proofread_lines", fake_proofreader({"设置已完成。": "設定が完了しました。"})
        ):
            await guard.minimax_ja_guard.async_post_call_success_hook({"model": "minimax"}, None, response)
        self.assertEqual(response.content[0].text, "設定が完了しました。")

    async def test_other_models_are_untouched(self):
        response = {"content": [{"type": "text", "text": "设置已完成。"}]}
        calls = []
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader({}, calls)):
            await guard.minimax_ja_guard.async_post_call_success_hook({"model": "haiku-fallback"}, None, response)
        self.assertEqual(calls, [])
        self.assertEqual(response["content"][0]["text"], "设置已完成。")


class LoaderTest(unittest.TestCase):
    def test_loads_like_litellm_config_loader(self):
        """LiteLLM は sys.modules に登録せずに exec_module する。dataclass 等がそれで落ちないこと。"""
        import importlib.util
        import os

        path = os.path.join(os.path.dirname(guard.__file__), "minimax_japanese_guard.py")
        spec = importlib.util.spec_from_file_location("minimax_japanese_guard", path)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        self.assertIsInstance(module.minimax_ja_guard, guard.CustomLogger)


class StreamTest(unittest.IsolatedAsyncioTestCase):
    FIX = {"设置已完成。": "設定が完了しました。"}

    async def test_text_block_is_corrected_and_order_is_kept(self):
        raw = build_stream(["## 結果\n", "设置已完成", "。\n次は確認してください。"])
        calls = []
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader(self.FIX, calls)):
            out = await run_stream(raw)
        events = parse_sse(joined(out))
        self.assertEqual(
            [event for event, _ in events],
            [
                "message_start",
                "content_block_start",
                "content_block_delta",
                "content_block_stop",
                "content_block_start",
                "content_block_delta",
                "content_block_stop",
                "message_delta",
                "message_stop",
            ],
        )
        text_delta = events[2][1]["delta"]
        self.assertEqual(text_delta["text"], "## 結果\n設定が完了しました。\n次は確認してください。")
        self.assertEqual(events[5][1]["delta"]["partial_json"], '{"command": "echo 设置"}')
        self.assertEqual(calls, [["设置已完成。"]])

    async def test_clean_stream_is_passed_through_byte_for_byte(self):
        raw = build_stream(["## 結果\n", "次は確認してください。"])
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader({})) as _:
            out = await run_stream(raw)
        self.assertEqual(joined(out), raw)

    async def test_split_chunks_give_the_same_result(self):
        raw = build_stream(["## 結果\n", "设置已完成", "。\n次は確認してください。"])
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader(self.FIX)):
            whole = joined(await run_stream(raw))
            split = joined(await run_stream(raw, chunk_size=3))
        self.assertEqual(whole, split)

    async def test_str_items_come_back_as_str(self):
        raw = build_stream(["设置已完成。"])
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader(self.FIX)):
            out = await run_stream(raw, items_as_str=True)
        self.assertTrue(all(isinstance(item, str) for item in out))
        self.assertIn("設定が完了しました。", "".join(out))

    async def test_proofread_failure_passes_original_text(self):
        raw = build_stream(["设置已完成。"])

        async def boom(lines):
            raise RuntimeError("down")

        with mock.patch.object(guard, "_proofread_lines", boom):
            out = await run_stream(raw)
        self.assertEqual(joined(out), raw)

    async def test_non_target_model_is_passed_through_without_proofreading(self):
        raw = build_stream(["设置已完成。"])
        calls = []
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader(self.FIX, calls)):
            out = await run_stream(raw, model="haiku-fallback")
        self.assertEqual(joined(out), raw)
        self.assertEqual(calls, [])

    async def test_unterminated_text_block_is_flushed_unchanged(self):
        raw = build_stream(["设置已完成。"])
        cut = raw.index(b"content_block_stop")  # 最初の stop より前で打ち切る
        with mock.patch.object(guard, "_proofread_lines", fake_proofreader(self.FIX)):
            out = await run_stream(raw[:cut])
        self.assertEqual(joined(out), raw[:cut])


if __name__ == "__main__":
    unittest.main()
