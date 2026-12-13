// A function called once whose hot loop has a loop inside it that never runs, so the frame
// enters at the outer loop. The entry carries the exit for the loop it is in, inner loop or not.
class TestOsrOuterLoop {
	static function outer(never:Bool):Int {
		var total = 0;
		var i = 0;
		while (i < 3000000) {
			total = (total + i * 3) & 0xffffff;
			if (never) {
				var j = 0;
				while (j < 4) {
					total = (total ^ j) & 0xffffff;
					j++;
				}
			}
			i++;
		}
		return total;
	}

	static function main() {
		Sys.println("outer=" + outer(Sys.args().length > 100));
	}
}
