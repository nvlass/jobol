package jobol.rt;

// Where DISPLAY writes and ACCEPT reads. Rt.setConsole installs one for the current thread
// (inherited by threads it starts); the default is an ANSI Terminal when stdin/stdout are a
// terminal, plain System.out / System.in otherwise.
public interface Console {
    // Attribute bits for displayAt / acceptAt.
    int HIGHLIGHT = 1, REVERSE = 2, BLINK = 4, UNDERLINE = 8, BLANK_SCREEN = 16, ERASE_EOL = 32,
        ERASE_EOS = 64, BELL = 128, SECURE = 256, PROMPT = 512, UPDATE = 1024, AUTO = 2048, BLANK_LINE = 4096;

    void display(String s, boolean newline);

    // Returns the next input line without its terminator, or "" at end of input.
    String accept();

    // DISPLAY ... AT. line/col are 1-based; 0 means "where the cursor is". fg/bg are COBOL colour
    // numbers 0-7, or -1 for the default. A line-oriented console just prints the text.
    default void displayAt(String s, int line, int col, int attrs, int fg, int bg) {
        if (!s.isBlank()) display(s, true);
    }

    // ACCEPT ... AT: reads at most len characters. With UPDATE, initial is shown and kept on an empty answer.
    default String acceptAt(int line, int col, int len, int attrs, int fg, int bg, char prompt, String initial) {
        String s = accept();
        if (s.isEmpty() && (attrs & UPDATE) != 0) return initial;
        return s.length() > len ? s.substring(0, len) : s;
    }
}
