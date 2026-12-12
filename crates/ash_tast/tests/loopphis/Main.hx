class Main {
	static var str = "";
	static var pos = 0;

	static function nextChar():Int {
		return StringTools.fastCodeAt(str, pos++);
	}

	// Flags that a switch inside a loop sets, read again by the next pass and by the test after
	// the switch: each needs a phi at the loop header.
	static function scan(text:String):String {
		str = text;
		pos = 1;
		var c = str.charCodeAt(0);
		var minus = c == '-'.code, digit = !minus, zero = c == '0'.code;
		var point = false, e = false, pm = false, end = false;
		var bad = false;
		while (true) {
			c = nextChar();
			switch (c) {
				case '0'.code:
					if (zero && !point)
						bad = true;
					if (minus) {
						minus = false;
						zero = true;
					}
					digit = true;
				case '1'.code, '2'.code, '3'.code, '4'.code, '5'.code, '6'.code, '7'.code, '8'.code, '9'.code:
					if (zero && !point)
						bad = true;
					if (minus)
						minus = false;
					digit = true;
					zero = false;
				case '.'.code:
					if (minus || point || e)
						bad = true;
					digit = false;
					point = true;
				case 'e'.code, 'E'.code:
					if (minus || zero || e)
						bad = true;
					digit = false;
					e = true;
				case '+'.code, '-'.code:
					if (!e || pm)
						bad = true;
					digit = false;
					pm = true;
				default:
					if (!digit)
						bad = true;
					pos--;
					end = true;
			}
			if (end)
				break;
		}
		return text + (bad ? " bad " : " ok ") + pos;
	}

	static function main() {
		for (s in ["12", "0", "-7", "1.5", "1e5", "1e+5", "01", "1.", "-", "2.5e-3"])
			Sys.println(scan(s + " "));
	}
}
