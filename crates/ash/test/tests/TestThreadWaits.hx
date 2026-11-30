// Waits in a thread: a mutex held while the other thread collects, and a lock
// waited for with and without a limit. The lines without times are the same in
// every engine.
class TestThreadWaits {
	static function main() {
		var mutex = new sys.thread.Mutex();
		var started = new sys.thread.Lock();
		var done = new sys.thread.Deque<String>();
		mutex.acquire();
		sys.thread.Thread.create(() -> {
			started.release();
			mutex.acquire();
			mutex.release();
			done.add("mutex taken");
		});
		started.wait();
		Sys.sleep(0.2);
		// Collections while the other thread waits for the mutex.
		var keep = [];
		for (i in 0...2000000) {
			var pair = [i, i];
			if (i % 1000 == 0)
				keep.push(pair);
		}
		Sys.println("allocated " + keep.length);
		mutex.release();
		Sys.println(done.pop(true));

		var gate = new sys.thread.Lock();
		sys.thread.Thread.create(() -> {
			var released = gate.wait();
			done.add("untimed wait " + released);
		});
		Sys.sleep(0.3);
		gate.release();
		Sys.println(done.pop(true));

		sys.thread.Thread.create(() -> {
			var released = new sys.thread.Lock().wait(0.2);
			done.add("timed wait " + released);
		});
		Sys.println(done.pop(true));
		Sys.println("end");
	}
}
