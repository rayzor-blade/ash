interface Shape {
	function area():Int;
}

class Dot implements Shape {
	public function new() {}

	public function area():Int {
		return 1;
	}
}

class Sq implements Shape {
	var s:Int;

	public function new(s:Int) {
		this.s = s;
	}

	public function area():Int {
		return s * s;
	}
}

class Big extends Sq {
	public function new(s:Int) {
		super(s);
	}

	override public function area():Int {
		return 100;
	}
}

class Main {
	// a local that holds one object of a class nothing overrides: that class's own function
	static function once(n:Int):Int {
		var s:Shape = new Dot();
		return s.area() + n;
	}

	static function looped(n:Int):Int {
		var s:Shape = new Dot();
		var t = 0;
		for (i in 0...n)
			t += s.area();
		return t;
	}

	// the local is assigned again, so it may hold either
	static function again(n:Int):Int {
		var s:Shape = new Dot();
		if (n > 0)
			s = new Sq(n);
		return s.area();
	}

	// a parameter may hold any implementation
	static function param(s:Shape):Int {
		return s.area();
	}

	// the class has a subclass that overrides the method
	static function overridden(n:Int):Int {
		var s:Shape = new Sq(n);
		return s.area();
	}

	// the loop's map is the compiler's local of the interface type, made from the parameter
	static function keyed(m:Map<String, Int>):Int {
		var t = 0;
		for (k => v in m)
			t += v + k.length;
		return t;
	}

	static function main() {}
}
