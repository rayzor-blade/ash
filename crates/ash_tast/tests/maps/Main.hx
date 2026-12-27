class Main {
	// the answer is tested for null and read as an integer
	static function bump(m:Map<String, Int>, k:String):Int {
		var c = m.get(k);
		var n = c == null ? 1 : c + 1;
		m.set(k, n);
		return n;
	}

	// only tested for null
	static function present(m:Map<String, Int>, k:String):Bool {
		return m.get(k) != null;
	}

	// only read as an integer
	static function value(m:Map<String, Int>, k:String):Int {
		return m.get(k);
	}

	// handed on as it is, so it has to be a box
	static function kept(m:Map<String, Int>, k:String):Null<Int> {
		return m.get(k);
	}

	// a value that is not an Int
	static function text(m:Map<String, String>, k:String):String {
		return m.get(k);
	}

	static function main() {}
}
