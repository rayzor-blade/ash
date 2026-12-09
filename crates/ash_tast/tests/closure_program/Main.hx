class Box {
	public var n:Int;

	public function new(n:Int) {
		this.n = n;
	}

	public function get():Int {
		return n;
	}

	public function getter():Void->Int {
		return get;
	}
}

class Sub extends Box {
	override public function get():Int {
		return n + 100;
	}
}

class Main {
	static function twice(f:Int->Int, x:Int):Int {
		return f(f(x));
	}

	static function sq(x:Int):Int {
		return x * x;
	}

	static function maker(n:Int):Int->Int {
		return function(x:Int) return x + n;
	}

	static function nested(a:Int, b:Int):Int {
		var f = function(x:Int) {
			var g = function(y:Int) return y + a + b + x;
			return g(1);
		}
		return f(2);
	}

	static function main() {
		var k = 10;
		var add = function(x:Int) return x + k;
		Sys.println("captured " + add(5));
		Sys.println("static " + twice(sq, 3));
		var m3 = maker(3);
		var m4 = maker(4);
		Sys.println("made " + m3(10) + " " + m4(10));
		Sys.println("nested " + nested(10, 20));
		var b = new Box(7);
		var s = new Sub(7);
		var g = b.getter();
		var h = s.getter();
		Sys.println("methods " + g() + " " + h());
		var total = 0;
		var acc = function(v:Int) total += v;
		acc(1);
		acc(2);
		Sys.println("total " + total);
	}
}
