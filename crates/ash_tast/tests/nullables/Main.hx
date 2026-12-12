class Main {
	static function find(xs:Array<Int>, x:Int):Null<Int> {
		for (i in 0...xs.length)
			if (xs[i] == x)
				return i;
		return null;
	}

	static function main() {
		var xs = [5, 6, 7];
		// a nullable number joins a string: a value is written, null is "null"
		Sys.println("at " + find(xs, 7));
		Sys.println("at " + find(xs, 9));
		// a nullable Int is a Float: unboxed, then converted
		var n:Null<Int> = find(xs, 6);
		var f:Float = n;
		Sys.println("float " + f / 4);
		var fl:Null<Float> = 2.5;
		Sys.println("nullable float " + fl);
		var none:Null<Float> = null;
		Sys.println("no float " + none);
		// == between a nullable and its plain type compares as a Dynamic: null differs from 0
		var c:Null<Bool> = null;
		Sys.println("bool " + (c == false) + " " + (c == true));
		c = false;
		Sys.println("bool " + (c == false) + " " + (c == true));
		Sys.println(c ? "then" : "else");
		var k:Null<Int> = 2;
		Sys.println("int " + (k == 2) + " " + (k == 0) + " " + (k < 3));
		k = null;
		Sys.println("null int " + (k == 0) + " " + (k == null));
	}
}
