class Animal {
	public function new() {}
}

class Dog extends Animal {
	public function new() {
		super();
	}
}

interface Speaks {
	function speak():String;
}

class Cat extends Animal implements Speaks {
	public function new() {
		super();
	}

	public function speak():String {
		return "meow";
	}
}

class Main {
	static function name(o:Dynamic):String {
		return Type.getClassName(Type.getClass(o));
	}

	static function parent(o:Dynamic):String {
		var s = Type.getSuperClass(Type.getClass(o));
		return s == null ? "none" : Type.getClassName(s);
	}

	static function main() {
		var d = new Dog();
		var c = new Cat();
		Sys.println("dog " + name(d) + " of " + parent(d));
		Sys.println("cat " + name(c) + " of " + parent(c));
		Sys.println("animal of " + parent(new Animal()));
		Sys.println(c.speak());
	}
}
