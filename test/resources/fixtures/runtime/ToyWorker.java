import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.OutputStreamWriter;
import java.net.StandardProtocolFamily;
import java.net.UnixDomainSocketAddress;
import java.nio.channels.Channels;
import java.nio.channels.SocketChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.Arrays;
import java.util.Base64;
import java.util.HexFormat;
import java.util.zip.ZipInputStream;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.util.regex.Pattern;

// A protocol fixture, not a JSON parser. It reads only the known test fields.
public class ToyWorker {
    private static String field(String json, String key) {
        var match = Pattern.compile("\"" + key + "\"\\s*:\\s*\"([^\"]*)\"").matcher(json);
        return match.find() ? match.group(1).replace("\\/", "/") : "";
    }

    private static long id(String json) {
        var match = Pattern.compile("\"id\"\\s*:\\s*(\\d+)").matcher(json);
        if (!match.find()) throw new IllegalArgumentException("No request ID");
        return Long.parseLong(match.group(1));
    }

    private static int number(String json, String key) {
        var match = Pattern.compile("\"" + key + "\"\\s*:\\s*(\\d+)").matcher(json);
        if (!match.find()) throw new IllegalArgumentException("No " + key);
        return Integer.parseInt(match.group(1));
    }

    private static void verifySeal(String frame, byte[] raw) throws Exception {
        var digest = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(raw));
        if (raw.length != number(frame, "size") || !digest.equals(field(frame, "digest"))) {
            throw new IllegalArgumentException("Bad seal");
        }
    }

    private static void send(BufferedWriter out, String frame) throws Exception {
        out.write(frame);
        out.newLine();
        out.flush();
    }

    private static void testBoundary(Path root, Path scratch) throws Exception {
        Files.writeString(scratch.resolve("scratch"), "ready");
        try {
            Files.writeString(root.resolve("unexpected"), "not allowed");
            throw new IllegalStateException("Package is writable");
        } catch (IOException expected) {
            // Some file providers cannot query whether a directory can create a file.
        }
    }

    private static void extensionPackage(String op) throws Exception {
        var in = new BufferedReader(new InputStreamReader(System.in, StandardCharsets.UTF_8));
        var request = in.readLine();
        var root = Path.of(field(request, op.equals("prepare") ? "snapshot" : "root"));
        var entry = field(request, "implementation");
        String contents;
        try {
            if (!entry.equals("greet.txt")) throw new IOException("Expected greet.txt.");
            contents = Files.readString(root.resolve(entry));
        } catch (IOException error) {
            System.out.printf("{\"ok\":false,\"error\":{\"code\":\"no-entry\",\"message\":\"%s: %s\"}}%n", op, error);
            return;
        }
        System.out.println(switch (op) {
            case "inspect" -> "{\"ok\":true,\"problems\":[]}";
            case "files" -> "{\"ok\":true,\"paths\":[\"greet.txt\"]}";
            case "prepare" -> contents.equals("refuse")
                ? "{\"ok\":false,\"error\":{\"code\":\"refused\",\"message\":\"Preparation refused.\"}}"
                : "{\"ok\":true,\"prepared\":{\"ready\":true},\"artifacts\":[]}";
            default -> throw new IllegalArgumentException("Unexpected operation: " + op);
        });
    }

    public static void main(String[] args) throws Exception {
        if (args.length == 1) {
            extensionPackage(args[0]);
            return;
        }
        if (args.length == 3 && args[2].equals("echo")) {
            testBoundary(Path.of(args[0]), Path.of(args[1]));
            var in = new BufferedReader(new InputStreamReader(System.in, StandardCharsets.UTF_8));
            System.out.println("{\"ok\":true,\"request\":" + in.readLine() + "}");
            return;
        }
        var root = Path.of(args[2]);
        var scratch = Path.of(args[1]);
        testBoundary(root, scratch);
        var mismatch = Files.exists(root.resolve("mismatch"));
        try (var socket = SocketChannel.open(StandardProtocolFamily.UNIX)) {
            socket.connect(UnixDomainSocketAddress.of(args[0]));
            var in = new BufferedReader(new InputStreamReader(Channels.newInputStream(socket), StandardCharsets.UTF_8));
            var out = new BufferedWriter(new OutputStreamWriter(Channels.newOutputStream(socket), StandardCharsets.UTF_8));
            var saved = "AAEC/w==";
            var upload = new ByteArrayOutputStream();
            byte[] converted = null;
            var service = "";
            var data = "unbound";
            Path extension = null;
            long reverseID = 0;
            String line;
            while ((line = in.readLine()) != null) {
                var op = field(line, "op");
                var id = id(line);
                String value = "null";
                switch (op) {
                    case "hello":
                        value = "{\"protocol_version\":" + (mismatch ? 2 : 1)
                            + ",\"capabilities\":[\"check_source\",\"format_source\",\"prompt_sections\",\"migrate_state\"]}";
                        break;
                    case "bind":
                        extension = Path.of(field(line, "package_dir"));
                        value = "{\"bound\":[\"greet\"],\"grants\":[{\"path\":\"" + extension
                            + "\",\"mode\":\"read\",\"reason\":\"Read the greeting.\"}]}";
                        break;
                    case "call":
                        value = "\"" + Files.readString(extension.resolve("greet.txt")) + "\"";
                        break;
                    case "bind_tools":
                        var added = field(line, "tool");
                        if (!added.isEmpty()) service = added;
                        else if (line.contains("[\"" + service + "\"]")) service = "";
                        break;
                    case "bind_data":
                        data = field(line, "example");
                        break;
                    case "eval":
                        var block = field(line, "block");
                        var source = field(line, "source");
                        send(out, "{\"event\":\"output\",\"block\":\"" + block
                             + "\",\"stream\":\"stdout\",\"data\":\"begin\"}");
                        var result = "42";
                        String stdout = "hello";
                        switch (source) {
                            case "crash": return;
                            case "garbage": send(out, "not JSON"); return;
                            case "wrong-block":
                                send(out, "{\"event\":\"output\",\"block\":\"other\",\"stream\":\"stdout\",\"data\":\"other\"}");
                                break;
                            case "large":
                                var chunk = "x".repeat(8192);
                                for (var n = 0; n < 3000; n++) out.write(chunk);
                                out.flush();
                                return;
                            case "settle":
                                var cancel = in.readLine();
                                if (!field(cancel, "op").equals("cancel") || !field(cancel, "call").equals(block)) {
                                    throw new IllegalArgumentException("Expected cancel for the active block");
                                }
                                send(out, "{\"id\":" + id(cancel) + ",\"value\":{}}");
                                send(out, "{\"event\":\"output\",\"block\":\"" + block
                                     + "\",\"stream\":\"stderr\",\"data\":\" unwind\"}");
                                value = "{\"stdout\":\"\",\"settled\":true}";
                                send(out, "{\"id\":" + id + ",\"value\":" + value + "}");
                                continue;
                            case "hang":
                                // Accept the control frame but do not finish the block.
                                in.readLine();
                                Thread.sleep(60_000);
                                return;
                            case "tool":
                            case "unbound":
                            case "wrong-call":
                                var target = source.equals("unbound") ? "unbound" : service;
                                var call = source.equals("wrong-call") ? "other" : block;
                                send(out, "{\"id\":" + (++reverseID) + ",\"op\":\"host_call\",\"call\":\""
                                     + call + "\",\"service\":\"" + target + "\",\"payload\":{\"x\":7}}");
                                result = "\"" + field(in.readLine(), "value") + "\"";
                                break;
                            case "package-version":
                                stdout = Files.readString(root.resolve("version.txt"));
                                break;
                            case "data": result = "\"" + data + "\""; break;
                            case "set": saved = "ChQe"; break;
                            case "set-large": saved = "QUFB".repeat(350_000); break;
                            case "get": result = "\"" + saved + "\""; break;
                        }
                        if (source.equals("get")) stdout = "restored:" + saved;
                        value = "{\"stdout\":\"" + stdout + "\",\"value\":" + result + ",\"settled\":true}";
                        break;
                    case "check_source":
                        value = switch (field(line, "source")) {
                            case "invalid" -> "{\"problems\":[\"Use a valid form.\"]}";
                            case "repair" -> "{\"problems\":[],\"source\":\"set\"}";
                            default -> "{\"problems\":[]}";
                        };
                        break;
                    case "format_source": value = "{\"source\":\"formatted\"}"; break;
                    case "prompt_sections": value = "{\"core\":\"Rules\",\"capabilities\":\"Live capabilities\"}"; break;
                    case "capture": value = "{\"values\":{\"saved\":\"" + saved
                                     + "\"},\"inventory\":{\"saved\":\"bytes\"},\"omissions\":{}}"; break;
                    case "restore": saved = field(line, "saved"); break;
                    case "state_chunk":
                        var offset = number(line, "offset");
                        if (field(line, "action").equals("write")) {
                            if (offset != upload.size()) throw new IllegalArgumentException("Bad offset");
                            upload.writeBytes(Base64.getDecoder().decode(field(line, "data")));
                        } else {
                            var dataPart = Arrays.copyOfRange(converted, offset, offset + number(line, "size"));
                            value = "{\"offset\":" + offset + ",\"data\":\"" + Base64.getEncoder().encodeToString(dataPart) + "\"}";
                        }
                        break;
                    case "migrate_state":
                        if (!field(line, "format_id").equals("old-toy")) throw new IllegalArgumentException("Bad format");
                        converted = null;
                        var revision = upload.toByteArray();
                        verifySeal(line, revision);
                        upload.reset();
                        try (var zip = new ZipInputStream(new ByteArrayInputStream(revision))) {
                            for (var entry = zip.getNextEntry(); entry != null; entry = zip.getNextEntry()) {
                                if (entry.getName().equals("helpers.old")) converted = zip.readAllBytes();
                                else if (!entry.getName().equals("manifest.json")) {
                                    send(out, "{\"id\":" + id + ",\"error\":{\"code\":\"unknown_state_artifact\",\"message\":\"Unknown artifact.\"}}");
                                    converted = null;
                                    break;
                                }
                            }
                        }
                        if (converted == null) continue;
                        var hash = HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(converted));
                        value = "{\"size\":" + converted.length + ",\"digest\":\"" + hash + "\"}";
                        break;
                    case "restore_state":
                        verifySeal(line, upload.toByteArray());
                        saved = upload.toString(StandardCharsets.UTF_8);
                        upload.reset();
                        break;
                    case "stop": return;
                    default: throw new IllegalArgumentException("Unexpected operation: " + op);
                }
                send(out, "{\"id\":" + id + ",\"value\":" + value + "}");
            }
        }
    }
}
