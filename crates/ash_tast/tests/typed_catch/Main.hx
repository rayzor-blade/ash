class MyErr {
	public var code:Int;

	public function new(c:Int) {
		code = c;
	}
}

class Main {
	// each typed catch asks its type's class value; a value no catch takes is thrown again
	static function typed(n:Int):Int {
		try {
			if (n > 3)
				throw new MyErr(n);
			if (n < 0)
				throw "negative";
			return n;
		} catch (e:MyErr) {
			return e.code;
		} catch (e:String) {
			return -2;
		}
	}

	static function main() {
		Sys.println("typed " + typed(2) + " " + typed(7) + " " + typed(-1));
	}
}
