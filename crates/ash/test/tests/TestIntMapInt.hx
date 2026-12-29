// An int map of Int takes its values unboxed. Everything the program prints is the same
// whichever way the map holds them, and does not depend on the order the map lists its keys.
class TestIntMapInt {
	static inline var MIN = 1000001;
	static inline var MAX = 1000002;
	static inline var NEG = 1000003;
	static inline var ZERO = 1000004;
	static inline var ABSENT = 1000005;

	static function count(keys:Array<Int>):Map<Int, Int> {
		var m = new Map<Int, Int>();
		for (k in keys) {
			var c = m.get(k);
			m.set(k, c == null ? 1 : c + 1);
		}
		return m;
	}

	static function sorted(m:Map<Int, Int>):Array<Int> {
		var keys = [for (k in m.keys()) k];
		keys.sort((a, b) -> a < b ? -1 : (a > b ? 1 : 0));
		return keys;
	}

	static function put(m:Map<Int, Int>, k:Int, v:Int) {
		m.set(k, v);
	}

	static function main() {
		var ks = [for (i in 0...6000) ((i * 7919) % 613) - 300];
		var m = count(ks);
		var keys = sorted(m);
		var sum = 0;
		for (k in keys)
			sum += m.get(k);
		Sys.println("count " + keys.length + " sum " + sum + " first " + keys[0] + "=" + m.get(keys[0]));

		var weighted = 0;
		for (k => v in m)
			weighted += v * (k & 15);
		var plain = 0;
		for (v in m)
			plain += v;
		Sys.println("weighted " + weighted + " plain " + plain);

		put(m, MIN, -2147483648);
		put(m, MAX, 2147483647);
		put(m, NEG, -1);
		put(m, ZERO, 0);
		Sys.println(m.get(MIN) + " " + m.get(MAX) + " " + m.get(NEG) + " " + m.get(ZERO));
		Sys.println((m.get(ZERO) == null) + " " + (m.get(ABSENT) == null) + " " + (m.get(NEG) == -1));
		var z = m.get(ZERO);
		var n = m.get(NEG);
		Sys.println("flags " + (z == 0) + " " + (n == -1) + " " + (z == null) + " " + (n == null));

		Sys.println(m.exists(ZERO) + " " + m.remove(ZERO) + " " + m.exists(ZERO) + " " + m.remove(ZERO));
		put(m, ZERO, 7);
		Sys.println("again " + m.get(ZERO) + " size " + sorted(m).length);

		var before = sorted(m).length;
		m.clear();
		Sys.println("cleared " + sorted(m).length + " of " + before + " " + m.get(NEG));
		put(m, 5, 5);
		Sys.println("after " + m.get(5) + " " + m.get(NEG));

		// the same object seen as a map of Dynamic: a null and a text are not Ints
		var s = new Map<Int, Int>();
		s.set(1, 1);
		s.set(2, 2);
		Sys.println("a " + s.get(1) + " b " + s.get(2));
		var d:Map<Int, Dynamic> = cast s;
		d.set(3, null);
		Sys.println("a " + s.get(1) + " c " + s.get(3) + " " + s.exists(3) + " b " + s.get(2));
		s.set(3, 9);
		s.set(1, s.get(1) + 10);
		Sys.println("a " + s.get(1) + " c " + s.get(3) + " b " + s.get(2) + " " + sorted(s).join(","));
		d.set(4, "text");
		Sys.println("t " + d.get(4) + " a " + s.get(1));

		var one = new Map<Int, Int>();
		one.set(-5, 3);
		Sys.println(one.toString());

		// a loop that keeps allocating while the map grows
		var big = new Map<Int, Int>();
		var junk = [];
		for (i in 0...20000) {
			var key = i % 3001;
			var c = big.get(key);
			big.set(key, c == null ? i : c + i);
			junk.push([i, i + 1]);
			if (junk.length > 500)
				junk = [];
		}
		var total = 0;
		for (v in big)
			total += v;
		Sys.println("big " + sorted(big).length + " " + total);
	}
}
