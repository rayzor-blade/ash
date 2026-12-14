class Animal {
	public var name:String;

	public function new(name:String) {
		this.name = name;
	}
}

class Dog extends Animal {}

class Cat extends Animal {}

class Main {
	static function describe(x:Dynamic):String {
		var s = Std.downcast(x, String);
		if (s != null)
			return "string " + s;
		var d = Std.downcast(x, Dog);
		if (d != null)
			return "dog " + d.name;
		var a = Std.downcast(x, Animal);
		if (a != null)
			return "animal " + a.name;
		return "other";
	}

	static function main() {
		Sys.println(describe("hello"));
		Sys.println(describe(new Dog("rex")));
		Sys.println(describe(new Cat("tom")));
		Sys.println(describe(12));
		Sys.println(describe(null));
		var b = new StringBuf();
		b.add("ab");
		b.add(7);
		b.add("cd");
		Sys.println(b.toString());
	}
}
