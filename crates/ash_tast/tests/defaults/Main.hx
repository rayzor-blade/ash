class Main {
	// a default that cannot be null is passed as a reference, null when it is left out
	static function scale(x:Int, by:Int = 3):Int {
		return x * by;
	}

	static function ratio(a:Float, b:Float = 0.5):Float {
		return a * b;
	}

	static function flag(on:Bool = true):Int {
		return on ? 1 : 0;
	}

	// a default that can be null is the value itself
	static function label(name:String, suffix:String = "!"):String {
		return name + suffix;
	}

	static function maybe(?n:Int):Int {
		return n == null ? -1 : n;
	}

	static function boxed():Int {
		var a:Array<Dynamic> = [1, "two", 3.5];
		return a.length;
	}

	static function main() {
		Sys.println("scale " + scale(5) + " " + scale(5, 2));
		Sys.println("ratio " + ratio(3) + " " + ratio(3, 2));
		Sys.println("flag " + flag() + " " + flag(false));
		Sys.println("label " + label("hi") + " " + label("hi", "?"));
		Sys.println("maybe " + maybe() + " " + maybe(4));
		var f = function(x:Int, y:Int = 10) return x + y;
		Sys.println("closure " + f(1) + " " + f(1, 2));
		Sys.println("dynamic " + boxed());
	}
}
