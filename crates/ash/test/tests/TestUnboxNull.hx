// charCodeAt answers Null<Int>. Every way a program can read it, at the edges
// where null, 0 and the largest unit meet: before the start, at the end, a NUL
// character, U+FFFF, and arithmetic on the result. A nullable Int that holds any
// integer, -1 and 0 included, is not taken for the null next to it.
class TestUnboxNull {
	static function describe(s:String):String {
		var out = [];
		for (i in -1...s.length + 2) {
			var c = s.charCodeAt(i);
			if (c == null)
				out.push("null");
			else if (c == 65)
				out.push("A");
			else if (c == 0)
				out.push("nul");
			else if (c != 66)
				out.push("#" + (c + 1));
			else
				out.push("B");
		}
		return out.join(",");
	}

	static function digits(s:String):Int {
		var n = 0;
		var i = 0;
		var c;
		while ((c = s.charCodeAt(i)) != null) {
			if (c >= 48 && c <= 57)
				n = n * 10 + (c - 48);
			i++;
		}
		return n;
	}

	static function countIfNull(s:String, from:Int):Int {
		var nulls = 0;
		for (i in from...from + 4)
			if (s.charCodeAt(i) == null)
				nulls++;
		return nulls;
	}

	static inline function pick(f:Bool, x:Int):Null<Int> {
		return f ? x : null;
	}

	static function use(f:Bool, x:Int):Int {
		var c = pick(f, x);
		if (c == null)
			return 100;
		return c + 1;
	}

	static function same(f:Bool, x:Int, k:Int):String {
		var c = pick(f, x);
		return c == k ? "equal" : "different";
	}

	static function main() {
		Sys.println(describe("AB"));
		Sys.println(describe(""));
		Sys.println(describe("A" + String.fromCharCode(0) + String.fromCharCode(0xFFFF) + "z"));
		Sys.println(digits("a1b2c3 45"));
		Sys.println(digits(""));
		Sys.println(countIfNull("xy", -2));
		Sys.println(countIfNull("xy", 0));
		var big = String.fromCharCode(0xFFFF);
		var c = big.charCodeAt(0);
		Sys.println(c == 65535);
		Sys.println(c != 65535);
		Sys.println(c + 1);
		for (x in [-2, -1, 0, 1, 62])
			Sys.println("use " + x + " " + use(true, x) + " " + use(false, x));
		for (k in [-1, 0, 5])
			Sys.println("same " + k + " " + same(true, -1, k) + " " + same(true, 0, k) + " " + same(false, 0, k));
		var t = 0;
		for (i in 0...3000)
			t += use(i % 2 == 0, -1) + use(i % 2 == 1, i);
		Sys.println("total " + t);
	}
}
