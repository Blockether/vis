import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.net.StandardProtocolFamily;
import java.net.UnixDomainSocketAddress;
import java.nio.channels.Channels;
import java.nio.channels.SocketChannel;
import java.nio.charset.StandardCharsets;
import java.util.HashSet;
import java.util.Set;
import java.util.regex.MatchResult;
import java.util.regex.Pattern;

public class EchoWorker {
    // The host sends validated JSON. Tokenize it to read the fields we use.
    private static final Pattern TOKEN = Pattern.compile("\"(?:[^\"\\\\]++|\\\\.)*+\"|[^\\s\",:{}\\[\\]]+|[{}\\[\\]:,]");
    private static String[] tokens(String json) {
        return TOKEN.matcher(json).results().map(MatchResult::group).toArray(String[]::new);
    }

    private static int end(String[] parts, int first) {
        int depth = 0;
        int i = first;
        do {
            switch (parts[i++]) {
                case "{", "[" -> depth++;
                case "}", "]" -> depth--;
            }
        } while (depth > 0);
        return i;
    }

    private static int field(String[] parts, int object, String name) {
        for (int i = object + 1; !parts[i].equals("}"); i = end(parts, i + 2) + 1) {
            if (parts[i].equals(quote(name))) return i + 2;
            if (parts[end(parts, i + 2)].equals("}")) break;
        }
        return -1;
    }

    private static String quote(String text) {
        var out = new StringBuilder("\"");
        for (char c : text.toCharArray()) {
            if (c == '"' || c == '\\') out.append('\\').append(c);
            else if (c < 32) out.append("\\u%04x".formatted((int) c));
            else out.append(c);
        }
        return out.append('"').toString();
    }

    private static String text(String token) {
        var out = new StringBuilder();
        for (int i = 1; i < token.length() - 1; i++) {
            char c = token.charAt(i);
            if (c == '\\') {
                c = switch (token.charAt(++i)) {
                    case 'b' -> '\b'; case 'f' -> '\f'; case 'n' -> '\n'; case 'r' -> '\r'; case 't' -> '\t';
                    case 'u' -> {
                        char decoded = (char) Integer.parseInt(token.substring(i + 1, i + 5), 16);
                        i += 4;
                        yield decoded;
                    }
                    default -> token.charAt(i);
                };
            }
            out.append(c);
        }
        return out.toString();
    }

    private static void send(BufferedWriter out, String frame) throws Exception {
        out.write(frame);
        out.write('\n');
        out.flush();
    }

    private static void reply(BufferedWriter out, String id, String value) throws Exception {
        send(out, "{\"id\":" + id + ",\"value\":" + value + "}");
    }

    private static void fault(BufferedWriter out, String id, String code, String message) throws Exception {
        send(out, "{\"id\":" + id + ",\"error\":{\"code\":" + quote(code) + ",\"message\":" + quote(message) + "}}");
    }

    private static void bindTools(Set<String> tools, String[] frame) {
        for (int i = field(frame, 0, "remove") + 1; !frame[i].equals("]"); i++) {
            if (!frame[i].equals(",")) tools.remove(text(frame[i]));
        }
        for (int i = field(frame, 0, "add") + 1; !frame[i].equals("]"); i++) {
            if (frame[i].equals(",")) continue;
            tools.add(text(frame[field(frame, i, "tool")]));
            i = end(frame, i) - 1;
        }
    }

    public static void main(String[] args) throws Exception {
        try (var socket = SocketChannel.open(StandardProtocolFamily.UNIX)) {
            socket.connect(UnixDomainSocketAddress.of(args[0]));
            var in = new BufferedReader(Channels.newReader(socket, StandardCharsets.UTF_8));
            var out = new BufferedWriter(Channels.newWriter(socket, StandardCharsets.UTF_8));
            var tools = new HashSet<String>();
            long reverseId = 0;
            for (String line; (line = in.readLine()) != null;) {
                var frame = tokens(line);
                var id = frame[field(frame, 0, "id")];
                switch (text(frame[field(frame, 0, "op")])) {
                    case "hello" -> reply(out, id, "{\"protocol_version\":1,\"capabilities\":[]}");
                    case "bind_tools" -> { bindTools(tools, frame); reply(out, id, "null"); }
                    case "bind_data" -> reply(out, id, "null"); // Echo has no variables.
                    case "stop", "cancel" -> { return; }
                    case "eval" -> {
                        var source = text(frame[field(frame, 0, "source")]);
                        var block = frame[field(frame, 0, "block")];
                        var command = source.split(" ", 3);
                        var toolCall = command.length == 3 && command[0].equals("tool");
                        if (toolCall && !tools.contains(command[1])) {
                            fault(out, id, "tool_not_bound", "Use a bound tool.");
                            continue;
                        }
                        var stdout = quote(toolCall ? command[2] : source);
                        send(out, "{\"event\":\"output\",\"block\":" + block + ",\"stream\":\"stdout\",\"data\":" + stdout + "}");
                        var value = stdout;
                        if (source.equals("wait")) {
                            // Read the next control frame in the outer loop.
                            continue;
                        }
                        if (toolCall) {
                            send(out, "{\"id\":" + (++reverseId) + ",\"op\":\"host_call\",\"call\":" + block
                                + ",\"service\":" + quote(command[1]) + ",\"payload\":" + stdout + "}");
                            var response = in.readLine();
                            if (response == null) return;
                            var answer = tokens(response);
                            if (field(answer, 0, "op") >= 0) return; // A cancel or stop replaces the reply.
                            int start = field(answer, 0, "value");
                            if (start < 0 || !answer[field(answer, 0, "id")].equals(Long.toString(reverseId))) {
                                fault(out, id, "tool_failed", "The tool did not return a value.");
                                continue;
                            }
                            value = String.join("", java.util.Arrays.copyOfRange(answer, start, end(answer, start)));
                        }
                        reply(out, id, "{\"stdout\":" + stdout + ",\"value\":" + value + ",\"settled\":true}");
                    }
                    default -> fault(out, id, "unknown_operation", "Use an operation that Echo supports.");
                }
            }
        }
    }
}
