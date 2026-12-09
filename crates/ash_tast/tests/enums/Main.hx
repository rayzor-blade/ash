enum Shape {
	Circle(r:Float);
	Rect(w:Float, h:Float);
	Dot;
}

enum Light {
	Red;
	Yellow;
	Green;
}

class Main {
	static function area(s:Shape):Float {
		return switch (s) {
			case Circle(r): 3 * r * r;
			case Rect(w, h): w * h;
			case Dot: 0;
		}
	}

	static function next(l:Light):Light {
		return switch (l) {
			case Red: Green;
			case Green: Yellow;
			case Yellow: Red;
		}
	}

	static function name(l:Light):String {
		return switch (l) {
			case Red: "red";
			case Yellow: "yellow";
			case Green: "green";
		}
	}

	// small integers are a jump table, with the arms that share a body
	static function kind(n:Int):String {
		return switch (n) {
			case 1: "one";
			case 2 | 3: "few";
			case 100: "hundred";
			default: "many";
		}
	}

	// values that are not small integers are compared one after another
	static function big(n:Int):Int {
		return switch (n) {
			case -5: 1;
			case 1000: 2;
			default: 0;
		}
	}

	static function word(s:String):Int {
		return switch (s) {
			case "a": 1;
			case "bb": 2;
			case "ccc": 3;
			default: 0;
		}
	}

	static function main() {
		Sys.println("area " + area(Circle(2)) + " " + area(Rect(2, 3)) + " " + area(Dot));
		Sys.println("light " + name(next(Red)) + " " + name(next(Green)) + " " + name(next(Yellow)));
		Sys.println("kind " + kind(1) + " " + kind(3) + " " + kind(100) + " " + kind(7));
		Sys.println("big " + big(-5) + " " + big(1000) + " " + big(3));
		Sys.println("word " + word("a") + " " + word("bb") + " " + word("ccc") + " " + word("zz"));
	}
}
