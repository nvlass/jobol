package jobol.rt;

import java.math.BigDecimal;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.Locale;
import javax.sql.DataSource;

// EXEC SQL at run time, over JDBC. Each thread has its connection: one set with setConnection (the
// caller commits and closes it), or one jobol opens on first use from the DataSource set with
// setDataSource, or else from the URL in the jobol.sql.url property or JOBOL_SQL_URL (with .user /
// _USER and .password / _PASSWORD). jobol commits and closes its own connection when the run unit
// ends, and rolls it back when the run fails. The driver must be on the classpath.
public final class Sql {
    private Sql() {}

    private static volatile DataSource dataSource;

    private static final class State {
        Connection conn;
        boolean own;
        int code;
        String state = "00000";
        String message = "";
        int rows;

        void ok() {
            code = 0;
            state = "00000";
            message = "";
            rows = 0;
        }

        void set(int code, String state, String message) {
            this.code = code;
            this.state = state;
            this.message = message == null ? "" : message;
        }
    }

    private static final ThreadLocal<State> STATE = ThreadLocal.withInitial(State::new);

    public static void setDataSource(DataSource ds) {
        dataSource = ds;
    }

    // A connection the caller manages: jobol neither commits it at the end of a run nor closes it.
    public static void setConnection(Connection c) {
        State s = STATE.get();
        s.conn = c;
        s.own = false;
    }

    private static String setting(String property, String env) {
        String v = System.getProperty(property);
        return v != null ? v : System.getenv(env);
    }

    private static Connection connection(State s) throws SQLException {
        if (s.conn != null && !s.conn.isClosed()) return s.conn;
        Connection c;
        if (dataSource != null) {
            c = dataSource.getConnection();
        } else {
            String url = setting("jobol.sql.url", "JOBOL_SQL_URL");
            if (url == null) {
                throw new SQLException("no database connection: set JOBOL_SQL_URL or -Djobol.sql.url", "08003", -900);
            }
            c = DriverManager.getConnection(url, setting("jobol.sql.user", "JOBOL_SQL_USER"),
                    setting("jobol.sql.password", "JOBOL_SQL_PASSWORD"));
        }
        c.setAutoCommit(false);
        s.conn = c;
        s.own = true;
        return c;
    }

    // A statement with ? for each input host variable; in holds their values (BigDecimal, String or
    // null). out has a letter per INTO variable: n for numeric, x for the rest, upper case when it has
    // an indicator. Returns the row of a SELECT ... INTO (null for a NULL column), or null when there
    // is no row or the statement failed; the outcome is in code(), state() and the rest.
    public static Object[] exec(String sql, Object[] in, String out) {
        State s = STATE.get();
        s.ok();
        try (PreparedStatement ps = connection(s).prepareStatement(sql)) {
            for (int i = 0; i < in.length; i++) ps.setObject(i + 1, in[i]);
            if (out.isEmpty()) {
                if (!ps.execute()) {
                    int n = ps.getUpdateCount();
                    s.rows = Math.max(n, 0);
                    if (n == 0 && changesRows(sql)) s.set(100, "02000", "no row was changed");
                }
                return null;
            }
            try (ResultSet rs = ps.executeQuery()) {
                if (!rs.next()) {
                    s.set(100, "02000", "no row was found");
                    return null;
                }
                if (rs.getMetaData().getColumnCount() != out.length()) {
                    s.set(-303, "07001", rs.getMetaData().getColumnCount() + " columns for " + out.length() + " host variables");
                    return null;
                }
                Object[] row = new Object[out.length()];
                for (int i = 0; i < row.length; i++) {
                    char k = out.charAt(i);
                    row[i] = Character.toLowerCase(k) == 'n' ? rs.getBigDecimal(i + 1) : rs.getString(i + 1);
                    if (rs.wasNull()) {
                        row[i] = null;
                        if (Character.isLowerCase(k)) {
                            s.set(-305, "22002", "column " + (i + 1) + " is NULL and its host variable has no indicator");
                            return null;
                        }
                    }
                }
                if (rs.next()) {
                    s.set(-811, "21000", "SELECT INTO found more than one row");
                    return null;
                }
                s.rows = 1;
                return row;
            }
        } catch (SQLException e) {
            fail(s, e);
            return null;
        }
    }

    private static boolean changesRows(String sql) {
        String t = sql.stripLeading().toUpperCase(Locale.ROOT);
        return t.startsWith("UPDATE") || t.startsWith("DELETE") || t.startsWith("INSERT") || t.startsWith("MERGE");
    }

    public static void commit() {
        end(true, false);
    }

    public static void rollback() {
        end(false, false);
    }

    // The end of a run unit: jobol's own connection is committed (or rolled back) and closed.
    public static void endRun() {
        State s = STATE.get();
        if (s.own) end(true, true);
    }

    public static void abortRun() {
        State s = STATE.get();
        if (s.own) end(false, true);
    }

    private static void end(boolean commit, boolean close) {
        State s = STATE.get();
        s.ok();
        if (s.conn == null) return;
        try {
            if (!s.conn.isClosed()) {
                if (commit) s.conn.commit();
                else s.conn.rollback();
            }
        } catch (SQLException e) {
            fail(s, e);
        } finally {
            if (close) {
                try {
                    s.conn.close();
                } catch (SQLException ignored) {
                    // closing after a failed commit
                }
                s.conn = null;
                s.own = false;
            }
        }
    }

    private static void fail(State s, SQLException e) {
        String state = e.getSQLState() == null ? "58000" : e.getSQLState();
        String message = e.getMessage() == null ? state : e.getMessage();
        s.set(sqlcode(e, state), state, message.length() > 70 ? message.substring(0, 70) : message);
    }

    // DB2's drivers report the SQLCODE as the error code; for others it comes from the SQLSTATE, for the
    // conditions programs usually test. Anything else is -1, with the driver's SQLSTATE.
    static int sqlcode(SQLException e, String state) {
        if (e.getErrorCode() < 0) return e.getErrorCode();
        switch (state) {
            case "23505": return -803;
            case "23503": return -530;
            case "23502": return -407;
            case "22001": return -404;
            case "22003": return -406;
            case "21000": return -811;
            case "40001": return -911;
            case "42S02": case "42P01": return -204;
            case "42S22": case "42703": return -206;
            default:
                if (state.startsWith("08")) return -900;
                if (state.startsWith("42")) return -104;
                return -1;
        }
    }

    public static int code() { return STATE.get().code; }
    public static String state() { return STATE.get().state; }
    public static String message() { return STATE.get().message; }
    public static int messageLength() { return STATE.get().message.length(); }
    public static int rows() { return STATE.get().rows; }
    public static String warning() { return STATE.get().code > 0 && STATE.get().code != 100 ? "W" : " "; }
    public static boolean isError() { return STATE.get().code < 0; }
    public static boolean isNotFound() { return STATE.get().code == 100; }
    public static boolean isWarning() { int c = STATE.get().code; return c > 0 && c != 100; }

    // VARCHAR host variables: the text's first len characters, and the length of what was stored.
    public static String varchar(String text, BigDecimal len) {
        return text.substring(0, Math.max(0, Math.min(text.length(), len.intValue())));
    }

    public static BigDecimal varLength(String value, int max) {
        return BigDecimal.valueOf(Math.min(value.length(), max));
    }
}
