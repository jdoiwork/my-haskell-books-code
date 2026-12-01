# Asking every member at once, in Python: asyncio.gather with
# return_exceptions=True keeps the failures as values, and wait_for gives
# each member a time limit. The shelves are coroutines that sleep.
# メンバー全員に一度に聞く（Python）：return_exceptions=True の
# asyncio.gather は、失敗を値として残す。wait_for で1人ずつ時間を区切る。
# 本棚は、眠るだけのコルーチン
import asyncio
import time


async def shelf(name: str, wait: float, broken: bool = False) -> list[str]:
    await asyncio.sleep(wait)
    if broken:
        raise ConnectionError(f"{name}: つながりません")
    return [f"{name} の本"]


# ANCHOR: procedural
# Python (procedural style: one after another)
# Python（手続き型スタイル：1人ずつ順に）
async def ask_one_by_one(members, limit):
    arrived, missing = [], []
    for name, ask in members:
        try:
            await asyncio.wait_for(ask(), limit)
            arrived.append(name)
        except Exception as e:
            missing.append((name, type(e).__name__))
    return arrived, missing
# ANCHOR_END: procedural


# ANCHOR: functional
# Python (functional style: everyone at once)
# Python（関数型スタイル：全員に一度に）
async def ask_all(members, limit):
    replies = await asyncio.gather(
        *(asyncio.wait_for(ask(), limit) for _, ask in members),
        return_exceptions=True,
    )
    arrived = [n for (n, _), r in zip(members, replies)
               if not isinstance(r, BaseException)]
    missing = [(n, type(r).__name__) for (n, _), r in zip(members, replies)
               if isinstance(r, BaseException)]
    return arrived, missing
# ANCHOR_END: functional


members = [
    ("ラムダくん", lambda: shelf("ラムダくん", 0)),
    ("遅い人1", lambda: shelf("遅い人1", 1)),
    ("遅い人2", lambda: shelf("遅い人2", 1)),
    ("Rust くん", lambda: shelf("Rust くん", 0, broken=True)),
]

start = time.monotonic()
together = asyncio.run(ask_all(members, 0.3))
took_all = time.monotonic() - start
assert together == (["ラムダくん"], [("遅い人1", "TimeoutError"),
                                     ("遅い人2", "TimeoutError"),
                                     ("Rust くん", "ConnectionError")])
assert took_all < 0.5, took_all

start = time.monotonic()
one = asyncio.run(ask_one_by_one(members, 0.3))
took_one = time.monotonic() - start
assert one == together
assert took_one >= 0.6, took_one
print(f"python: at once {took_all:.1f} s, one by one {took_one:.1f} s")
