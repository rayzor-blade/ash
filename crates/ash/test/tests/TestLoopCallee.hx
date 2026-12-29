/**
	A loop function calls a helper too large for the inliner. Once its caller
	compiles, nothing ticks either of them, so the loop's own iterations are all
	the heat either has. The helper reaches the top tier because the loop did.
**/
class TestLoopCallee {
	static function shape(curve:Int, t:Float):Float {
		var x = t < 0 ? 0.0 : t > 1 ? 1.0 : t;
		return switch curve {
			case 0: x;
			case 1: x * x;
			case 2: x < 0.5 ? 2 * x * x : 1 - 2 * (1 - x) * (1 - x);
			case 3: (1 - Math.cos(x * Math.PI)) / 2;
			case 4: x * x * (2.70158 * x - 1.70158);
			case 5: x == 1 ? 1 : 1 - Math.pow(2, -10 * x);
			default: Math.sqrt(x);
		}
	}

	static function kernel(a:hl.Bytes, n:Int):Float {
		var s = 0.0;
		for (i in 0...n) {
			var t = (i & 1023) / 1024.0;
			var k = i & 3;
			// A loop inside the loop, so the outer one has no re-tier exit and
			// only the iterations it counts can take it to the top tier.
			while (k > 0) {
				t = t * 0.5 + 0.25;
				k--;
			}
			s += shape(i % 7, t);
			a.setF64((i & 1023) << 3, s);
		}
		return s;
	}

	static function caller(a:hl.Bytes, n:Int):Float {
		return kernel(a, n);
	}

	static function main() {
		var a = new hl.Bytes(8 * 1024);
		var t = 0.0;
		// Straight-line from interpreted code, so both functions get lower-tier code
		// before the caller does.
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		t += kernel(a, 100);
		Sys.sleep(0.3);
		for (i in 0...3000)
			t += caller(a, 1024);
		Sys.sleep(0.5);
		for (i in 0...3000)
			t += caller(a, 1024);
		Sys.println("done " + (t != 0));
	}
}
