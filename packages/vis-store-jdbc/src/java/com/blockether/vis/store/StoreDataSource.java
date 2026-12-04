package com.blockether.vis.store;

import java.sql.SQLException;
import java.util.function.Function;
import org.sqlite.SQLiteConfig;
import org.sqlite.SQLiteConnection;
import org.sqlite.SQLiteDataSource;

/** Registers the store's text decoder on each physical SQLite connection. */
public final class StoreDataSource extends SQLiteDataSource {
    private final Function<byte[], String> decode;

    public StoreDataSource(SQLiteConfig config, Function<byte[], String> decode) {
        super(config);
        this.decode = decode;
    }

    @Override
    public SQLiteConnection getConnection(String user, String password) throws SQLException {
        SQLiteConnection connection = super.getConnection(user, password);
        try {
            org.sqlite.Function.create(connection, "vis_text", new org.sqlite.Function() {
                @Override
                protected void xFunc() throws SQLException {
                    String text = decode.apply(value_blob(0));
                    if (text == null) {
                        result();
                    } else {
                        result(text);
                    }
                }
            }, 1, org.sqlite.Function.FLAG_DETERMINISTIC);
            return connection;
        } catch (SQLException | RuntimeException e) {
            try {
                connection.close();
            } catch (SQLException closeError) {
                e.addSuppressed(closeError);
            }
            throw e;
        }
    }
}
