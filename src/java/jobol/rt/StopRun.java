package jobol.rt;

// Thrown by STOP RUN. It unwinds every active CALL (each program closes its own files on the way
// out) and is caught by the run() of the program that started the run unit.
public final class StopRun extends RuntimeException {
    public StopRun() {
        super("STOP RUN", null, false, false);
    }
}
