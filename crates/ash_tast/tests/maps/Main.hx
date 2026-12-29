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

	// an Int that is never null
	static function put(m:Map<String, Int>, k:String, v:Int):Void {
		m.set(k, v);
	}

	// a value that may be null, which the map has to be able to hold
	static function putMaybe(m:Map<String, Int>, k:String, v:Null<Int>):Void {
		m.set(k, v);
	}

	static function putText(m:Map<String, String>, k:String, v:String):Void {
		m.set(k, v);
	}

	// the same, for an int map
	static function bumpAt(m:Map<Int, Int>, k:Int):Int {
		var c = m.get(k);
		var n = c == null ? 1 : c + 1;
		m.set(k, n);
		return n;
	}

	static function presentAt(m:Map<Int, Int>, k:Int):Bool {
		return m.get(k) != null;
	}

	static function valueAt(m:Map<Int, Int>, k:Int):Int {
		return m.get(k);
	}

	static function keptAt(m:Map<Int, Int>, k:Int):Null<Int> {
		return m.get(k);
	}

	static function textAt(m:Map<Int, String>, k:Int):String {
		return m.get(k);
	}

	static function putAt(m:Map<Int, Int>, k:Int, v:Int):Void {
		m.set(k, v);
	}

	static function putMaybeAt(m:Map<Int, Int>, k:Int, v:Null<Int>):Void {
		m.set(k, v);
	}

	static function putTextAt(m:Map<Int, String>, k:Int, v:String):Void {
		m.set(k, v);
	}

	static function main() {}
}
