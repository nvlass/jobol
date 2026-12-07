package jobol.rt;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;

// A real text terminal driven with ANSI escape sequences. ACCEPT ... AT edits its field in raw mode
// (via stty on Unix-like systems): typing stops at the field length, Backspace and the left/right
// arrows edit, Enter or Tab finishes. Without stty it falls back to an ordinary echoed line.
public final class Terminal implements Console {
    private static final int[] ANSI_COLOR = {0, 4, 2, 6, 1, 5, 3, 7}; // COBOL 0-7 -> ANSI 30-37
    private final PrintStream out;
    private final InputStream in;

    public Terminal(PrintStream out, InputStream in) {
        this.out = out;
        this.in = in;
    }

    public void display(String s, boolean newline) {
        out.print(s);
        if (newline) out.print('\n');
        out.flush();
    }

    public String accept() {
        try {
            ByteArrayOutputStream line = new ByteArrayOutputStream();
            int b;
            while ((b = in.read()) != -1 && b != '\n') if (b != '\r') line.write(b);
            return line.toString(StandardCharsets.ISO_8859_1);
        } catch (IOException e) {
            throw new RuntimeException(e);
        }
    }

    private String sgr(int attrs, int fg, int bg) {
        StringBuilder sb = new StringBuilder("\033[0");
        if ((attrs & HIGHLIGHT) != 0) sb.append(";1");
        if ((attrs & UNDERLINE) != 0) sb.append(";4");
        if ((attrs & BLINK) != 0) sb.append(";5");
        if ((attrs & REVERSE) != 0) sb.append(";7");
        if (fg >= 0 && fg < 8) sb.append(";3").append(ANSI_COLOR[fg]);
        if (bg >= 0 && bg < 8) sb.append(";4").append(ANSI_COLOR[bg]);
        return sb.append('m').toString();
    }

    private void position(StringBuilder sb, int line, int col, int attrs) {
        if ((attrs & BLANK_SCREEN) != 0) sb.append("\033[2J\033[H");
        if (line > 0) sb.append("\033[").append(line).append(';').append(Math.max(col, 1)).append('H');
        else if (col > 0) sb.append("\033[").append(col).append('G');
        if ((attrs & BLANK_LINE) != 0) sb.append("\033[2K");
        if ((attrs & ERASE_EOL) != 0) sb.append("\033[K");
        if ((attrs & ERASE_EOS) != 0) sb.append("\033[J");
        if ((attrs & BELL) != 0) sb.append('\007');
    }

    public void displayAt(String s, int line, int col, int attrs, int fg, int bg) {
        StringBuilder sb = new StringBuilder();
        position(sb, line, col, attrs);
        sb.append(sgr(attrs, fg, bg)).append(s).append("\033[0m");
        out.print(sb);
        out.flush();
    }

    public String acceptAt(int line, int col, int len, int attrs, int fg, int bg, char prompt, String initial) {
        StringBuilder pre = new StringBuilder();
        position(pre, line, col, attrs);
        out.print(pre);
        out.print("\0337"); // save the field's start position
        out.flush();
        String saved = stty("-g");
        if (saved == null || stty("-icanon -echo min 1") == null) {
            String s = accept();
            if (s.isEmpty() && (attrs & UPDATE) != 0) return initial;
            return s.length() > len ? s.substring(0, len) : s;
        }
        try {
            return edit(len, attrs, fg, bg, prompt, (attrs & UPDATE) != 0 ? initial.stripTrailing() : "");
        } catch (IOException e) {
            throw new RuntimeException(e);
        } finally {
            stty(saved.strip());
            out.print("\033[0m");
            out.flush();
        }
    }

    private String edit(int len, int attrs, int fg, int bg, char prompt, String start) throws IOException {
        StringBuilder buf = new StringBuilder(start.length() > len ? start.substring(0, len) : start);
        int pos = buf.length();
        char fill = (attrs & PROMPT) != 0 ? prompt : ' ';
        while (true) {
            StringBuilder sb = new StringBuilder("\0338").append(sgr(attrs, fg, bg));
            for (int i = 0; i < len; i++) {
                sb.append(i < buf.length() ? ((attrs & SECURE) != 0 ? '*' : buf.charAt(i)) : fill);
            }
            sb.append("\0338");
            if (pos > 0) sb.append("\033[").append(pos).append('C');
            out.print(sb);
            out.flush();
            if ((attrs & AUTO) != 0 && buf.length() >= len) break;
            int c = in.read();
            if (c == -1 || c == '\r' || c == '\n' || c == '\t') break;
            if (c == 127 || c == 8) {
                if (pos > 0) buf.deleteCharAt(--pos);
            } else if (c == 27) {
                if (in.read() == '[') {
                    int k = in.read();
                    if (k == 'D' && pos > 0) pos--;
                    else if (k == 'C' && pos < buf.length()) pos++;
                }
            } else if (c >= 32 && buf.length() < len) {
                buf.insert(pos++, (char) c);
            }
        }
        return buf.toString();
    }

    private static String stty(String args) {
        try {
            Process p = new ProcessBuilder("sh", "-c", "stty " + args + " < /dev/tty")
                .redirectErrorStream(true).start();
            String result = new String(p.getInputStream().readAllBytes(), StandardCharsets.ISO_8859_1);
            return p.waitFor() == 0 ? result : null;
        } catch (IOException e) {
            return null;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return null;
        }
    }
}
