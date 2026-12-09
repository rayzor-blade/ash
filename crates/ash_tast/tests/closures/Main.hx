class Box {
	public var n:Int;
	public var cb:Int->Int;

	public function new(n:Int) {
		this.n = n;
	}

	public function get():Int {
		return n;
	}

	public function getter():Void->Int {
		return get;
	}

	public function callCb(x:Int):Int {
		return cb(x);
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

	// a closure with no captured variable
	static function noCapture():Int {
		var f = function(x:Int) return x * 2;
		return f(21);
	}

	// one captured Int: the environment is a tuple of one
	static function oneInt():Int {
		var k = 10;
		var f = function(x:Int) return x + k;
		return f(5);
	}

	// two captured values
	static function two(a:Int, b:Float):Float {
		var f = function(x:Int) return x + a + b;
		return f(1);
	}

	// one captured object: it is the closure's own argument, with no environment
	static function oneObject(o:Box):Int {
		var f = function() return o.n;
		return f();
	}

	static function maker(n:Int):Int->Int {
		return function(x:Int) return x + n;
	}

	static function useMaker():Int {
		var add3 = maker(3);
		var add4 = maker(4);
		return add3(10) * 100 + add4(10);
	}

	// a static method as a value
	static function viaStatic():Int {
		return twice(sq, 3);
	}

	// the inner closure takes what the outer one's environment holds, and one local of the outer
	static function nested(a:Int, b:Int):Int {
		var f = function(x:Int) {
			var g = function(y:Int) return y + a + b + x;
			return g(1);
		}
		return f(2);
	}

	// the inner closure takes only what the outer one's environment holds
	static function shared(a:Int, b:Int):Int {
		var f = function(x:Int) {
			var g = function(y:Int) return y + a;
			return g(x) + b;
		}
		return f(2);
	}

	// a method as a value, and one that a subclass overrides
	static function method(b:Box):Int {
		var g = b.get;
		return g();
	}

	static function methodOf(b:Box):Int {
		var g = b.getter();
		return g();
	}

	// a call of a variable that holds a function
	static function field(b:Box, x:Int):Int {
		b.cb = function(v:Int) return v + b.n;
		return b.callCb(x);
	}

	static function callResult(n:Int):Int {
		return maker(n)(7);
	}

	static function main() {
		Sys.println(noCapture() + oneInt() + useMaker() + viaStatic());
	}
}
