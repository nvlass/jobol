package jobol.rt;

// Where DISPLAY writes and ACCEPT reads. Rt.setConsole installs one for the current thread
// (inherited by threads it starts); the default is System.out / System.in.
public interface Console {
    void display(String s, boolean newline);

    // Returns the next input line without its terminator, or "" at end of input.
    String accept();
}
