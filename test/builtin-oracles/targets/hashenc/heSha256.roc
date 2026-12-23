app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Star
import CryptoOracle
import Sha256Ref

## `Crypto.SHA256`: `hash`, `hash_chunks`, `Hasher.empty`/`write`/`finish`
## and every `Digest` method, against the plain-Roc FIPS 180-4 reference
## and the NIST example digests.
named : List(U8), List(U8), U16, List(U8) -> CryptoOracle.Input
named = |prefix, unit, repeat, cuts| { prefix, unit, repeat, cuts, bad: 'z', at: 17 }

ascii : Str -> List(U8)
ascii = |s| s.to_utf8()

algo : CryptoOracle.Algo(Crypto.SHA256.Digest, Crypto.SHA256.Hasher)
algo = {
	name: "heSha256",
	kind: "SHA256",
	hash: Crypto.SHA256.hash,
	hash_chunks: Crypto.SHA256.hash_chunks,
	empty: Crypto.SHA256.Hasher.empty,
	write: Crypto.SHA256.Hasher.write,
	finish: Crypto.SHA256.Hasher.finish,
	to_bytes: Crypto.SHA256.Digest.to_bytes,
	to_hex: Crypto.SHA256.Digest.to_hex,
	from_bytes: Crypto.SHA256.Digest.from_bytes,
	from_hex: Crypto.SHA256.Digest.from_hex,
	is_eq: Crypto.SHA256.Digest.is_eq,
	to_inspect: Crypto.SHA256.Digest.to_inspect,
	reference: Sha256Ref.digest,
	golden: [
		("NIST empty", named([], [], 0, [0, 0]), "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"),
		("NIST abc", named(ascii("abc"), [], 0, [1, 1]), "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),
		("NIST 448-bit", named(ascii("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"), [], 0, [2, 0, 1]), "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"),
		("NIST 896-bit", named(ascii("abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"), [], 0, [3, 4, 5]), "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1"),
		("NIST million a", named([], List.repeat('a', 1000), 1000, [5, 6, 9, 10]), "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"),
	],
	max_message: 1000000,
}

target = Star.suite([
	CryptoOracle.suite(
		algo,
		[
			("55 bytes in padding-edge chunks", named(List.repeat(7, 55), [], 0, [2, 0, 0])),
			("56 bytes split at 55", named(List.repeat(8, 56), [], 0, [2])),
			("63 bytes", named(List.repeat(9, 63), [], 0, [4, 0])),
			("64 bytes split at 1", named(List.repeat(10, 64), [], 0, [1])),
			("65 bytes split at 64", named(List.repeat(11, 65), [], 0, [5])),
			("one block per chunk", named([], List.from_iter((0.U8).until(64)), 4, [5, 5, 5])),
			("off-block chunks", named(ascii("x"), List.repeat(0xFF, 119), 3, [7, 6, 3, 2])),
		],
	),
	Bench.workload({ name: "SHA-256 hash", cases: CryptoOracle.sizes, setup: |n| List.repeat(0x61, n), run: |bytes| Crypto.SHA256.hash(bytes).to_bytes(), max_growth: Linear }),
	Bench.workload({ name: "SHA-256 write", cases: CryptoOracle.sizes, setup: |n| List.repeat(0x61, n), run: |bytes| Crypto.SHA256.Hasher.empty().write(bytes).finish().to_bytes(), max_growth: Linear }),
	Bench.workload({
		name: "SHA-256 hash_chunks",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.repeat(List.repeat(0x61, 64), n),
		run: |chunks| Crypto.SHA256.hash_chunks(chunks.iter()).to_bytes(),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "SHA-256 multi-write",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.repeat(List.repeat(0x61, 64), n),
		run: |chunks| chunks.fold(Crypto.SHA256.Hasher.empty(), Crypto.SHA256.Hasher.write).finish().to_bytes(),
		max_growth: Linear,
	}),
])
