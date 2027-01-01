class TestHotReloadLoop {
    @:hlNative("std", "sys_set_loop")
    static function setLoop(f:() -> Void):Void {}

    static var frames = 0;
    static var seen = 0;
    static var acc = 0;

    // Calls nothing and prints nothing: once the tiers compile it, no call of
    // the interpreter returns while the loop runs.
    static function frame():Void {
        var a = acc;
        for (i in 0...20000) a = (a * 31 + i) & 0xFFFF;
        acc = a;
        frames++;
        seen++;
        if (seen == 1) Sys.println("reloaded");
        if (seen == 3) {
            Sys.println("done");
            Sys.exit(0);
        }
    }

    static function main() {
        if (seen != 0) Sys.println("unexpected");
        setLoop(frame);
        Sys.println("ready");
    }
}
