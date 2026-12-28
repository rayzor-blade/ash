// A string map of Int takes its values unboxed. Everything the program prints is the same
// whichever way the map holds them, and does not depend on the order the map lists its keys.
class TestMapInt {
	static function count(words:Array<String>):Map<String, Int> {
		var m = new Map<String, Int>();
		for (w in words) {
			var c = m.get(w);
			m.set(w, c == null ? 1 : c + 1);
		}
		return m;
	}

	static function sorted(m:Map<String, Int>):Array<String> {
		var keys = [for (k in m.keys()) k];
		keys.sort((a, b) -> a < b ? -1 : (a > b ? 1 : 0));
		return keys;
	}

	static function put(m:Map<String, Int>, k:String, v:Int) {
		m.set(k, v);
	}

	static function main() {
		var words = [for (i in 0...6000) "w" + ((i * 7919) % 613)];
		var m = count(words);
		var keys = sorted(m);
		var sum = 0;
		for (k in keys)
			sum += m.get(k);
		Sys.println("count " + keys.length + " sum " + sum + " first " + keys[0] + "=" + m.get(keys[0]));

		var weighted = 0;
		for (k => v in m)
			weighted += v * k.length;
		var plain = 0;
		for (v in m)
			plain += v;
		Sys.println("weighted " + weighted + " plain " + plain);

		put(m, "min", -2147483648);
		put(m, "max", 2147483647);
		put(m, "neg", -1);
		put(m, "zero", 0);
		Sys.println(m.get("min") + " " + m.get("max") + " " + m.get("neg") + " " + m.get("zero"));
		Sys.println((m.get("zero") == null) + " " + (m.get("absent") == null) + " " + (m.get("neg") == -1));
		var z = m.get("zero");
		var n = m.get("neg");
		Sys.println("flags " + (z == 0) + " " + (n == -1) + " " + (z == null) + " " + (n == null));

		Sys.println(m.exists("zero") + " " + m.remove("zero") + " " + m.exists("zero") + " " + m.remove("zero"));
		put(m, "zero", 7);
		Sys.println("again " + m.get("zero") + " size " + sorted(m).length);

		var before = sorted(m).length;
		m.clear();
		Sys.println("cleared " + sorted(m).length + " of " + before + " " + m.get("neg"));
		put(m, "after", 5);
		Sys.println("after " + m.get("after") + " " + m.get("neg"));

		// the same object seen as a map of Dynamic: a null and a text are not Ints
		var s = new Map<String, Int>();
		s.set("a", 1);
		s.set("b", 2);
		Sys.println("a " + s.get("a") + " b " + s.get("b"));
		var d:Map<String, Dynamic> = cast s;
		d.set("c", null);
		Sys.println("a " + s.get("a") + " c " + s.get("c") + " " + s.exists("c") + " b " + s.get("b"));
		s.set("c", 9);
		s.set("a", s.get("a") + 10);
		Sys.println("a " + s.get("a") + " c " + s.get("c") + " b " + s.get("b") + " " + sorted(s).join(","));
		d.set("t", "text");
		Sys.println("t " + d.get("t") + " a " + s.get("a"));

		var one = new Map<String, Int>();
		one.set("k", 3);
		Sys.println(one.toString());

		// a loop that keeps allocating while the map grows
		var big = new Map<String, Int>();
		var junk = [];
		for (i in 0...20000) {
			var key = "k" + (i % 3001);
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
