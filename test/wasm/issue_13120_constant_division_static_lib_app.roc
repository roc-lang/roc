app [main!] { pf: platform "./static-lib-platform/main.roc" }

# Divisions, remainders and modulos of 128-bit integers by constants, and Dec
# multiplications by literals, over values the compiler cannot see through.
# The sums equal the general operations' results.
main! = |seed| {
    var $x = 1311768467463790320.I128 + seed.to_i128()
    var $i128_div = 0.I128
    var $i128_rem = 0.I128
    var $i128_mod = 0.I128
    var $u128_div = 0.U128
    var $u128_rem = 0.U128
    var $dec = 0.I128
    for i in (0.U64).until(400) {
        $x = $x.times_wrap(6364136223846793005).plus_wrap(1442695040888963407).times_wrap(-2862933555777941757)
        s = $x.shr_wrap((i % 127).to_u8_wrap())
        u = $x.to_u128_wrap().shr_zf_wrap((i % 128).to_u8_wrap())

        $i128_div = $i128_div.plus_wrap(s // 100).plus_wrap(s // 7).plus_wrap(s // -3).plus_wrap(s // 1_000_000_000_000_000_000).plus_wrap(s // -64).plus_wrap(s // 12345678901234567890123).plus_wrap(s // 170141183460469231731687303715884105727).plus_wrap(s // -170141183460469231731687303715884105728).plus_wrap(s // 1)
        $i128_rem = $i128_rem.plus_wrap(s % 100).plus_wrap(s % 7).plus_wrap(s % -3).plus_wrap(s % 1_000_000_000_000_000_000).plus_wrap(s % -64).plus_wrap(s % 12345678901234567890123)
        $i128_mod = $i128_mod.plus_wrap(s.mod_by(100)).plus_wrap(s.mod_by(-7)).plus_wrap(s.mod_by(1_000_000_000_000_000_000)).plus_wrap(s.mod_by(-64)).plus_wrap(s.mod_by(-12345678901234567890123))
        $u128_div = $u128_div.plus_wrap(u // 100).plus_wrap(u // 3).plus_wrap(u // 10_000_000_000_000_000_000).plus_wrap(u // 170141183460469231731687303715884105729).plus_wrap(u // 340282366920938463463374607431768211455).plus_wrap(u // 4096).plus_wrap(u // 1)
        $u128_rem = $u128_rem.plus_wrap(u % 100).plus_wrap(u % 3).plus_wrap(u % 10_000_000_000_000_000_000).plus_wrap(u % 170141183460469231731687303715884105729).plus_wrap(u.mod_by(340282366920938463463374607431768211455))

        wide = Dec.from_attos($x.shr_wrap((1 + i % 126).to_u8_wrap()))
        narrow = Dec.from_attos($x.shr_wrap((2 + i % 125).to_u8_wrap()))
        small = Dec.from_attos($x.shr_wrap((18 + i % 109).to_u8_wrap()))
        $dec = $dec.plus_wrap((wide * 1.08).to_attos()).plus_wrap((1.08 * wide).to_attos()).plus_wrap((wide * 0.5).to_attos()).plus_wrap((narrow * 3.0).to_attos()).plus_wrap((narrow * -2.5).to_attos()).plus_wrap((small * 0.000001).to_attos()).plus_wrap((small * 123456.789).to_attos())
    }
    "${$i128_div.to_str()} ${$i128_rem.to_str()} ${$i128_mod.to_str()} ${$u128_div.to_str()} ${$u128_rem.to_str()} ${$dec.to_str()}"
}
