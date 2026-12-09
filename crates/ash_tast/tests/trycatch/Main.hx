class Main {
	static function plain(n:Int):Int {
		try {
			if (n > 3)
				throw "big";
			return n;
		} catch (e:Dynamic) {
			return -1;
		}
	}

	// a local the body assigns is read by the handler and after it
	static function written(n:Int):Int {
		var r = 0;
		try {
			r = n;
			if (n > 3)
				throw "big";
			r = n + 1;
		} catch (e:Dynamic) {
			r += 100;
		}
		return r;
	}

	static function value(n:Int):Int {
		return try {
			if (n > 3)
				throw "x";
			n * 2;
		} catch (e:Dynamic) {
			-7;
		};
	}

	// continue and break leave the region, and a throw reaches the handler of the same pass
	static function loop(n:Int):Int {
		var total = 0;
		for (i in 0...n) {
			try {
				if (i == 2)
					continue;
				if (i == 5)
					break;
				if (i == 3)
					throw "three";
				total += i;
			} catch (e:Dynamic) {
				total += 100;
			}
		}
		return total;
	}

	// a handler that throws reaches the outer one
	static function nested(n:Int):Int {
		var log = 0;
		try {
			try {
				if (n > 0)
					throw "inner";
				log = 1;
			} catch (e:Dynamic) {
				log = 2;
				throw "again";
			}
		} catch (e:Dynamic) {
			log += 10;
		}
		return log;
	}

	// a return inside the region closes it
	static function returnInLoop(n:Int):Int {
		for (i in 0...10) {
			try {
				if (i == n)
					return i * 10;
			} catch (e:Dynamic) {}
		}
		return -1;
	}

	static function main() {
		Sys.println("plain " + plain(1) + " " + plain(9));
		Sys.println("written " + written(2) + " " + written(9));
		Sys.println("value " + value(2) + " " + value(9));
		Sys.println("loop " + loop(8));
		Sys.println("nested " + nested(0) + " " + nested(1));
		Sys.println("return " + returnInLoop(4) + " " + returnInLoop(40));
	}
}
