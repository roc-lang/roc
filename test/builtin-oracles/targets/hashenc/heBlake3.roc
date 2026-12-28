app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Star
import CryptoOracle
import Blake3Ref

## `Crypto.BLAKE3`: `hash`, `hash_chunks`, `Hasher.empty`/`write`/`finish`
## and every `Digest` method, against the plain-Roc BLAKE3 reference and the
## official BLAKE3 test vectors (input byte i is i mod 251).
named : List(U8), List(U8), U16, List(U8) -> CryptoOracle.Input
named = |prefix, unit, repeat, cuts| { prefix, unit, repeat, cuts, bad: 0x20, at: 40 }

## The official vector input of length n, as a prefix [0, r) followed by
## the 251-byte period rotated to start at r.
vector : U64, List(U8) -> CryptoOracle.Input
vector = |n, cuts| {
	r = n % 251
	unit = List.from_iter((r.to_u8_wrap()).until(251)).concat(List.from_iter((0.U8).until(r.to_u8_wrap())))
	named(List.from_iter((0.U8).until(r.to_u8_wrap())), unit, (n // 251).to_u16_wrap(), cuts)
}

algo : CryptoOracle.Algo(Crypto.BLAKE3.Digest, Crypto.BLAKE3.Hasher)
algo = {
	name: "heBlake3",
	kind: "BLAKE3",
	hash: Crypto.BLAKE3.hash,
	hash_chunks: Crypto.BLAKE3.hash_chunks,
	empty: Crypto.BLAKE3.Hasher.empty,
	write: Crypto.BLAKE3.Hasher.write,
	finish: Crypto.BLAKE3.Hasher.finish,
	to_bytes: Crypto.BLAKE3.Digest.to_bytes,
	to_hex: Crypto.BLAKE3.Digest.to_hex,
	from_bytes: Crypto.BLAKE3.Digest.from_bytes,
	from_hex: Crypto.BLAKE3.Digest.from_hex,
	is_eq: Crypto.BLAKE3.Digest.is_eq,
	to_inspect: Crypto.BLAKE3.Digest.to_inspect,
	reference: Blake3Ref.digest,
	golden: [
		("abc", named("abc".to_utf8(), [], 0, [1]), "6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85"),
		("vector 0", vector(0, [0]), "af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262"),
		("vector 1", vector(1, [1, 0]), "2d3adedff11b61f14c886e35afa036736dcd87a74d27b5c1510225d0f592e213"),
		("vector 1023", vector(1023, [10]), "10108970eeda3eb932baac1428c7a2163b0e924c9a9e25b35bba72b28f70bd11"),
		("vector 1024", vector(1024, [10, 0]), "42214739f095a406f3fc83deb889744ac00df831c10daa55189b5d121c855af7"),
		("vector 1025", vector(1025, [10]), "d00278ae47eb27b34faecf67b4fe263f82d5412916c1ffd97c8cb7fb814b8444"),
		("vector 2048", vector(2048, [9, 11, 0]), "e776b6028c7cd22a4d0ba182a8bf62205d2ef576467e838ed6f2529b85fba24a"),
		("vector 2049", vector(2049, [11, 10]), "5f4d72f40d7a5f82b15ca2b2e44b1de3c2ef86c426c95c1af0b6879522563030"),
		("vector 3072", vector(3072, [10, 10]), "b98cb0ff3623be03326b373de6b9095218513e64f1ee2edd2525c7ad1e5cffd2"),
		("vector 3073", vector(3073, [5, 5]), "7124b49501012f81cc7f11ca069ec9226cecb8a2c850cfe644e327d22d3e1cd3"),
		("vector 4096", vector(4096, [10, 10, 10]), "015094013f57a5277b59d8475c0501042c0b642e531b0a1c8f58d2163229e969"),
		("vector 4097", vector(4097, [11, 11, 11]), "9b4052b38f1c5fc8b1f9ff7ac7b27cd242487b3d890d15c96a1c25b8aa0fb995"),
		("vector 5120", vector(5120, [9]), "9cadc15fed8b5d854562b26a9536d9707cadeda9b143978f319ab34230535833"),
		("vector 5121", vector(5121, [3]), "628bd2cb2004694adaab7bbd778a25df25c47b9d4155a55f8fbd79f2fe154cff"),
		("vector 6144", vector(6144, [10, 10, 10, 10, 10]), "3e2e5b74e048f3add6d21faab3f83aa44d3b2278afb83b80b3c35164ebeca205"),
		("vector 6145", vector(6145, [0, 1]), "f1323a8631446cc50536a9f705ee5cb619424d46887f3c376c695b70e0f0507f"),
		("vector 7168", vector(7168, [4, 9]), "61da957ec2499a95d6b8023e2b0e604ec7f6b50e80a9678b89d2628e99ada77a"),
		("vector 7169", vector(7169, [11]), "a003fc7a51754a9b3c7fae0367ab3d782dccf28855a03d435f8cfe74605e7817"),
		("vector 8192", vector(8192, [10, 10, 10, 10, 10, 10, 10]), "aae792484c8efe4f19e2ca7d371d8c467ffb10748d8a5a1ae579948f718a2a63"),
		("vector 8193", vector(8193, [10, 10, 10, 10, 10, 10, 10, 0]), "bab6c09cb8ce8cf459261398d2e7aef35700bf488116ceb94a36d0f5f1b7bc3b"),
		("vector 16384", vector(16384, [2]), "f875d6646de28985646f34ee13be9a576fd515f76b5b0a26bb324735041ddde4"),
		("vector 31744", vector(31744, [10, 6]), "62b6960e1a44bcc1eb1a611a8d6235b6b4b78f32e7abc4fb4c6cdcce94895c47"),
		("vector 102400", vector(102400, [10, 11]), "bc3e3d41a1146b069abffad3c0d44860cf664390afce4d9661f7902e7943e085"),
	],
	max_message: 102400,
}

target = Star.suite([
	CryptoOracle.suite(
		algo,
		[
			("one block short of a chunk", named([], List.repeat(5, 64), 15, [5, 5, 5, 5])),
			("a chunk and a block", named(List.repeat(6, 64), List.repeat(7, 1024), 1, [6, 9])),
			("55 bytes", named(List.repeat(1, 55), [], 0, [2, 0])),
			("56 bytes", named(List.repeat(2, 56), [], 0, [3])),
			("63 bytes", named(List.repeat(3, 63), [], 0, [4])),
			("64 bytes", named(List.repeat(4, 64), [], 0, [5, 0])),
			("65 bytes", named(List.repeat(5, 65), [], 0, [6])),
			("merkle tree > 8 KiB", vector(9000, [10, 10, 10, 10])),
		],
	),
	Bench.workload({ name: "BLAKE3 hash", cases: CryptoOracle.sizes, setup: |n| List.repeat(0x61, n), run: |bytes| Crypto.BLAKE3.hash(bytes).to_bytes(), max_growth: Linear }),
	Bench.workload({ name: "BLAKE3 write", cases: CryptoOracle.sizes, setup: |n| List.repeat(0x61, n), run: |bytes| Crypto.BLAKE3.Hasher.empty().write(bytes).finish().to_bytes(), max_growth: Linear }),
	Bench.workload({
		name: "BLAKE3 hash_chunks",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.repeat(List.repeat(0x61, 64), n),
		run: |chunks| Crypto.BLAKE3.hash_chunks(chunks.iter()).to_bytes(),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "BLAKE3 multi-write",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.repeat(List.repeat(0x61, 64), n),
		run: |chunks| chunks.fold(Crypto.BLAKE3.Hasher.empty(), Crypto.BLAKE3.Hasher.write).finish().to_bytes(),
		max_growth: Linear,
	}),
])
