// Asking every member's shelf at once, in TypeScript: fetch with a time
// limit for each (AbortSignal.timeout), and Promise.allSettled, which
// waits for all of them and never stops at the first failure. The
// shelves here are a stand-in fetch that waits, or cannot connect.
// メンバーの本棚に一度に聞く（TypeScript）：1人ずつ時間を区切った fetch
// （AbortSignal.timeout）と、全員を待ち、最初の失敗で止まらない
// Promise.allSettled。ここの本棚は、待つか、つながらない、代わりの fetch
type Member = { name: string; url: string };

// ANCHOR: procedural
// TypeScript (procedural style: one after another)
// TypeScript（手続き型スタイル：1人ずつ順に）
async function askOneByOne(members: Member[], ms: number) {
  const arrived: string[] = [];
  const missing: string[] = [];
  for (const m of members) {
    try {
      await fetch(`${m.url}/works`, { signal: AbortSignal.timeout(ms) });
      arrived.push(m.name);
    } catch {
      missing.push(m.name);
    }
  }
  return { arrived, missing };
}
// ANCHOR_END: procedural

// ANCHOR: functional
// TypeScript (functional style: everyone at once)
// TypeScript（関数型スタイル：全員に一度に）
async function askAll(members: Member[], ms: number) {
  const replies = await Promise.allSettled(
    members.map((m) =>
      fetch(`${m.url}/works`, { signal: AbortSignal.timeout(ms) })
        .then((r) => r.json() as Promise<unknown[]>),
    ),
  );
  return members.map((m, i) => {
    const r = replies[i];
    return r.status === "fulfilled"
      ? { name: m.name, works: r.value }
      : { name: m.name, why: (r.reason as Error).name };
  });
}
// ANCHOR_END: functional

// A stand-in fetch: the port says how many ms the shelf takes; port 1
// cannot connect. It stops when the signal says so, as fetch does.
// 代わりの fetch：ポートが、本棚が答えるまでの ms。ポート 1 はつながらない。
// 合図が来たら止まるのは、本物の fetch と同じ
const fakeFetch = (input: string | URL | Request, init?: RequestInit) =>
  new Promise<Response>((ok, ng) => {
    const port = Number(new URL(String(input)).port);
    if (port === 1) return ng(new TypeError("fetch failed"));
    const timer = setTimeout(() => ok(new Response("[]")), port - 8000);
    init?.signal?.addEventListener("abort", () => {
      clearTimeout(timer);
      ng(init.signal?.reason);
    });
  });
globalThis.fetch = fakeFetch;

function check(ok: boolean, what: string) {
  if (!ok) throw new Error(what);
}

async function main() {
  const members: Member[] = [
    { name: "ラムダくん", url: "http://127.0.0.1:8000" },
    { name: "遅い人1", url: "http://127.0.0.1:9000" },
    { name: "遅い人2", url: "http://127.0.0.1:9000" },
    { name: "遅い人3", url: "http://127.0.0.1:9000" },
    { name: "Rust くん", url: "http://127.0.0.1:1" },
  ];

  let start = Date.now();
  const together = await askAll(members, 300);
  const tookAll = Date.now() - start;
  const whys = together.map((r) => ("why" in r ? r.why : "ok"));
  check(whys.join() === "ok,TimeoutError,TimeoutError,TimeoutError,TypeError",
        whys.join());
  check(tookAll < 800, `all at once took ${tookAll} ms`);

  start = Date.now();
  const oneByOne = await askOneByOne(members, 300);
  const tookOne = Date.now() - start;
  check(oneByOne.arrived.join() === "ラムダくん", oneByOne.arrived.join());
  check(tookOne >= 900, `one by one took ${tookOne} ms`);
  console.log(`ts: at once ${tookAll} ms, one by one ${tookOne} ms`);
}

main();
