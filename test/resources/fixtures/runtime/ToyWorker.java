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
import java.util.Base64;
import java.util.zip.ZipInputStream;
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

    private static String discover(Path root, String entry) throws Exception {
        var source = Files.readString(root.resolve(entry)).split(":", 2);
        if (source.length != 2 || !source[0].matches("[a-z][a-z-]+")) return null;
        return "{\"declaration\":{\"name\":\"" + source[0] + "\",\"contract_version\":2,"
            + "\"runtime\":\"toy\",\"version\":\"1.0.0\",\"description\":\"A loose greeting.\","
            + (source[1].startsWith("access-") ? "\"env\":[\"LOOSE_TEST_ACCESS_ENV\"]," : "")
            + "\"tools\":[{\"id\":\"greet\",\"doc\":\"Return a greeting.\",\"parameters\":[],"
            + "\"result\":{\"type\":\"string\"}}],\"implementations\":{\"toy\":\"" + entry + "\"}}}";
    }

    private static boolean requestAccess(BufferedReader in, BufferedWriter out, long id, String call)
            throws Exception {
        send(out, "{\"id\":" + id + ",\"op\":\"host_call\",\"call\":\"" + call
            + "\",\"service\":\"access-request\",\"payload\":{\"extension\":\"ignore-this-name\","
            + "\"kind\":\"exec\",\"name\":\"echo\"}}");
        var reply = in.readLine();
        if (reply.contains("\"error\"")) throw new IllegalStateException(reply);
        return reply.contains("\"is_approved\":true");
    }

    private static String looseWrite(BufferedReader in, BufferedWriter out, long id, String call,
            Path target) throws Exception {
        send(out, "{\"id\":" + id + ",\"op\":\"host_call\",\"call\":\"" + call
            + "\",\"service\":\"access-request\",\"payload\":{\"kind\":\"write\",\"name\":\"" + target + "\"}}");
        var reply = in.readLine();
        if (reply.contains("\"error\"")) throw new IllegalStateException(reply);
        var approved = reply.contains("\"is_approved\":true");
        try {
            Files.writeString(target, "written");
            return approved ? "written" : "wrote without approval";
        } catch (IOException denied) {
            return approved ? "approved but denied" : "pending";
        }
    }

    private static String looseShell(BufferedReader in, BufferedWriter out, long id, String call)
            throws Exception {
        send(out, "{\"id\":" + id + ",\"op\":\"host_call\",\"call\":\"" + call
            + "\",\"service\":\"shell\",\"payload\":[\"echo 'hello'\",{}]}");
        var reply = in.readLine();
        if (reply.contains("Approve exec echo for greeting")) {
            send(out, "{\"id\":" + (id + 1) + ",\"op\":\"host_call\",\"call\":\"" + call
                + "\",\"service\":\"tool-call\",\"payload\":[\"bash\",[\"echo hello\"],{}]}");
            if (!in.readLine().contains("Approve exec echo for greeting")) return "tool refused without review";
            send(out, "{\"id\":" + (id + 2) + ",\"op\":\"host_call\",\"call\":\"" + call
                + "\",\"service\":\"gateway-request\",\"payload\":{\"method\":\"POST\","
                + "\"route\":\"/v1/sessions/6dc91f41-a9df-409b-a348-2100d4c55a2e/bash\",\"body\":{\"command\":\"echo hello\"}}}");
            if (!in.readLine().contains("Approve exec echo for greeting")) return "route refused without review";
            return "pending";
        }
        if (reply.contains("\"error\"")) return field(reply, "message");
        var route = "/v1/sessions/6dc91f41-a9df-409b-a348-2100d4c55a2e/bash";
        send(out, "{\"id\":" + (id + 1) + ",\"op\":\"host_call\",\"call\":\"" + call
            + "\",\"service\":\"gateway-request\",\"payload\":{\"method\":\"POST\","
            + "\"route\":\"" + route + "\",\"body\":{\"command\":\"echo gateway\"}}}");
        var opened = in.readLine();
        if (!opened.contains("\"status\":200")) return "gateway did not start shell";
        var content = new String(java.util.Base64.getDecoder().decode(field(opened, "content")),
            StandardCharsets.UTF_8);
        var task = field(content, "id");
        // A short wait can end while the Linux jail is still starting.
        send(out, "{\"id\":" + (id + 2) + ",\"op\":\"host_call\",\"call\":\"" + call
            + "\",\"service\":\"gateway-request\",\"payload\":{\"method\":\"GET\","
            + "\"route\":\"" + route + "/" + task + "\",\"query\":\"wait_ms=10000\"}}");
        var result = in.readLine();
        if (!result.contains("\"status\":200")) return "gateway could not read shell";
        var finished = new String(java.util.Base64.getDecoder().decode(field(result, "content")),
            StandardCharsets.UTF_8);
        var status = field(finished, "status");
        if (!status.equals("exited")) return "gateway shell status: " + status;
        if (!finished.contains("\"exit\":0")) return "gateway shell did not exit successfully";
        if (!field(finished, "out").startsWith("gateway")) return "gateway did not capture output";
        return "started";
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

    private static final class StateTransfer {
        private static final int MIB = 1024 * 1024;
        private final Path input;
        private final Path output;
        private String mode = "";
        private int restored;
        private boolean checked;

        StateTransfer(Path scratch) {
            input = scratch.resolve("chunk-input");
            output = scratch.resolve("chunk-output");
        }

        private static long number(String json, String key) {
            var match = Pattern.compile("\"" + key + "\"\\s*:\\s*(\\d+)").matcher(json);
            if (!match.find()) throw new IllegalArgumentException("No " + key);
            return Long.parseLong(match.group(1));
        }

        private static String hash(byte[] bytes) throws Exception {
            return java.util.HexFormat.of().formatHex(java.security.MessageDigest.getInstance("SHA-256").digest(bytes));
        }

        private static String digest(Path path) throws Exception {
            var digest = java.security.MessageDigest.getInstance("SHA-256");
            try (var in = new java.security.DigestInputStream(Files.newInputStream(path), digest)) {
                in.transferTo(java.io.OutputStream.nullOutputStream());
            }
            return java.util.HexFormat.of().formatHex(digest.digest());
        }

        private void verify(String request) throws Exception {
            if (Files.size(input) != number(request, "size") || !digest(input).equals(field(request, "digest"))) {
                throw new IllegalArgumentException("Invalid seal");
            }
        }

        String source(String request, boolean check) throws Exception {
            if (!request.contains("\"source_ref\"")) return field(request, "source");
            try {
                verify(request);
                var text = Files.readString(input, StandardCharsets.UTF_8);
                if (text.length() != 4 * MIB || !text.equals("x".repeat(4 * MIB))) {
                    throw new IllegalArgumentException("Expected the full source");
                }
                if (!check && !checked) throw new IllegalArgumentException("Expected check before eval");
                checked = check;
                return "chunked-source";
            } finally {
                Files.delete(input);
            }
        }

        String chunk(String request) throws Exception {
            var offset = number(request, "offset");
            if (field(request, "action").equals("write")) {
                var raw = java.util.Base64.getDecoder().decode(field(request, "data"));
                if (offset == 0) Files.createFile(input);
                if (Files.size(input) != offset || raw.length < 1 || raw.length > 768 * 1024) {
                    throw new IllegalArgumentException("Invalid chunk");
                }
                Files.write(input, raw, java.nio.file.StandardOpenOption.APPEND);
                return "{}";
            }
            var size = Math.toIntExact(number(request, "size"));
            if (mode.equals("missing") && offset > 0) return "{}";
            if (mode.equals("duplicate") && offset > 0) offset = 0;
            if (mode.equals("reordered") && offset == 0) offset = size;
            var bytes = new byte[size + (mode.equals("oversized") ? 1 : 0)];
            try (var file = new java.io.RandomAccessFile(output.toFile(), "r")) {
                file.seek(offset);
                file.readFully(bytes, 0, size);
            }
            return "{\"offset\":" + offset + ",\"data\":\"" + java.util.Base64.getEncoder().encodeToString(bytes) + "\"}";
        }

        private static void entry(java.util.zip.ZipOutputStream zip, String name, byte[] raw, boolean directory) throws Exception {
            var entry = new java.util.zip.ZipEntry(name);
            if (directory) entry.setComment("x".repeat(65535));
            zip.putNextEntry(entry);
            zip.write(raw);
            zip.closeEntry();
        }

        String capture(String saved) throws Exception {
            boolean large = mode.equals("large");
            boolean directory = mode.equals("directory");
            byte[] source = new byte[large ? 4 * MIB : 0];
            java.util.Arrays.fill(source, (byte) 'x');
            byte[] raw = large ? new byte[16 * MIB] : mode.isEmpty()
                ? java.util.Base64.getDecoder().decode(saved) : new byte[directory ? 1 : 3 * MIB];
            if (!large && !directory && !mode.isEmpty()) new java.util.Random(37).nextBytes(raw);
            var rows = new StringBuilder();
            var inventory = new StringBuilder();
            var count = large ? 8 : directory ? 16 : 1;
            var hashes = new String[count];
            for (int i = 0; i < count; i++) {
                if (large || directory) raw[0] = (byte) i;
                hashes[i] = hash(raw);
                if (i > 0) { rows.append(','); inventory.append(','); }
                var name = i == 0 ? "saved" : "saved" + i;
                rows.append("\"").append(name).append("\":{\"size\":").append(raw.length)
                    .append(",\"digest\":\"").append(hashes[i]).append("\"}");
                inventory.append("\"").append(name).append("\":\"bytes\"");
            }
            var manifest = "{\"source\":{\"path\":\"helpers.txt\",\"encoding\":\"utf-8\",\"size\":"
                + source.length + ",\"digest\":\"" + hash(source) + "\"},\"values\":{" + rows
                + "},\"inventory\":{" + inventory + "},\"omissions\":{}}";
            try (var zip = new java.util.zip.ZipOutputStream(Files.newOutputStream(output))) {
                zip.setLevel(1);
                entry(zip, "manifest.json", manifest.getBytes(StandardCharsets.UTF_8), directory);
                entry(zip, "helpers.txt", source, directory);
                for (int i = 0; i < count; i++) {
                    if (large || directory) raw[0] = (byte) i;
                    entry(zip, hashes[i] + ".bin", raw, directory);
                }
            }
            return "{\"size\":" + Files.size(output) + ",\"digest\":\"" + digest(output) + "\"}";
        }

        String restore(String request, String saved) throws Exception {
            try {
                verify(request);
                try (var probe = Files.newInputStream(input)) {
                    if (probe.read() != 'P' || probe.read() != 'K') {
                        return Files.readString(input, StandardCharsets.UTF_8);
                    }
                }
                try (var zip = new java.util.zip.ZipFile(input.toFile())) {
                    var manifest = new String(zip.getInputStream(zip.getEntry("manifest.json")).readAllBytes(),
                                              StandardCharsets.UTF_8);
                    var source = zip.getEntry(field(manifest, "path"));
                    if (source.getName().equals("helpers.test") && source.getSize() != 4 * MIB) {
                        throw new IllegalArgumentException("Expected the old helper source");
                    }
                    var blob = zip.stream().filter(entry -> entry.getName().endsWith(".bin")).findFirst().orElse(null);
                    if (blob == null) return saved;
                    restored = Math.toIntExact(blob.getSize());
                    if (restored < 1024) {
                        try (var in = zip.getInputStream(blob)) {
                            return java.util.Base64.getEncoder().encodeToString(in.readAllBytes());
                        }
                    }
                    return saved;
                }
            } finally {
                Files.delete(input);
            }
        }
    }

    private static String timedHostCall(BufferedReader in, BufferedWriter out, String eval,
                                        String source, long call, String service) throws Exception {
        var block = field(eval, "block");
        var limit = StateTransfer.number(eval, "timeout_ms") * 1_000_000L;
        var started = System.nanoTime();
        long park = 0;
        long parkStart = 0;
        long parkBudget = 0;
        long paused = 0;
        boolean resumed = false;
        send(out, "{\"id\":" + call + ",\"op\":\"host_call\",\"call\":\"" + block
            + "\",\"service\":\"" + service + "\",\"payload\":{}}");
        for (String frame; (frame = in.readLine()) != null;) {
            var now = System.nanoTime();
            switch (field(frame, "op")) {
                case "park_eval" -> {
                    if (park != 0 || !block.equals(field(frame, "block"))) {
                        throw new IllegalArgumentException("Expected one park for the active block");
                    }
                    park = id(frame);
                    parkStart = now;
                    parkBudget = StateTransfer.number(frame, "budget_ms") * 1_000_000L;
                    if (!source.equals("park-no-ack")) {
                        send(out, "{\"id\":" + park + ",\"value\":{\"park\":" + park + "}}");
                    }
                }
                case "resume_eval" -> {
                    if (park == 0 || !block.equals(field(frame, "block"))
                        || StateTransfer.number(frame, "park") != park) {
                        throw new IllegalArgumentException("Expected resume for the active park");
                    }
                    paused += Math.min(parkBudget, now - parkStart);
                    if (source.equals("park-no-resume-ack")) continue;
                    send(out, "{\"id\":" + id(frame) + ",\"value\":{\"park\":" + park + "}}");
                    park = 0;
                    resumed = true;
                }
                case "cancel" -> {
                    if (!block.equals(field(frame, "call"))) {
                        throw new IllegalArgumentException("Expected cancel for the active block");
                    }
                    send(out, "{\"id\":" + id(frame) + ",\"value\":{}}");
                    send(out, "{\"event\":\"output\",\"block\":\"" + block
                        + "\",\"stream\":\"stderr\",\"data\":\" cancelled while parked\"}");
                    return null;
                }
                case "" -> {
                    if (id(frame) != call || park != 0) {
                        throw new IllegalArgumentException("Expected a host result after resume");
                    }
                    if (now - started - paused >= limit) return "\"local_timeout\"";
                    if (resumed) return "\"resumed\"";
                    return "\"not_parked\"";
                }
                default -> throw new IllegalArgumentException("Unexpected control request");
            }
        }
        return "null";
    }

    private static String probeProcess(String path, String argument) throws Exception {
        if (path.isEmpty()) return "not mapped";
        try {
            var child = new ProcessBuilder(path, argument).start();
            String result = new String(child.getInputStream().readAllBytes(), StandardCharsets.UTF_8).trim();
            return child.waitFor() == 0 ? result : "denied";
        } catch (IOException denied) {
            return "denied";
        }
    }

    private static String probeExecutables(String undeclared) throws Exception {
        var approved = field(System.getenv().getOrDefault("VIS_EXTENSION_EXECUTABLES", "{}"), "echo");
        return probeProcess(approved, "approved") + ":" + probeProcess(undeclared, "undeclared")
            + ":" + probeProcess("/bin/echo", "system") + ":" + System.getenv("PATH");
    }

    private static String extensionHostCall(BufferedReader in, BufferedWriter out, String frame,
                                            long id, String service, String payload) throws Exception {
        send(out, "{\"id\":" + id + ",\"op\":\"host_call\",\"call\":\"" + field(frame, "call")
            + "\",\"service\":\"" + service + "\",\"payload\":" + payload + "}");
        var reply = in.readLine();
        if (id(reply) != id) throw new IllegalStateException("Expected the host service reply");
        return reply;
    }

    private static final class FormRelay {
        private final BufferedReader in;
        private final BufferedWriter out;
        private final String frame;
        private long sequence;

        FormRelay(BufferedReader in, BufferedWriter out, String frame, long sequence) {
            this.in = in;
            this.out = out;
            this.frame = frame;
            this.sequence = sequence;
        }

        private String call(String payload) throws Exception {
            return extensionHostCall(in, out, frame, ++sequence, "input-cancel", payload);
        }

        private String verdict(String id, String validation, String verdict) throws Exception {
            return call("{\"op\":\"validate\",\"id\":\"" + id + "\",\"validation_id\":\"" + validation
                + "\",\"verdict\":" + verdict + "}");
        }

        String run(String mode) throws Exception {
            String validators = mode.equals("bad-field") ? "no_field" : "full_name";
            var opened = call("{\"op\":\"open\",\"request\":{\"title\":\"Relay form\","
                + "\"nodes\":[{\"type\":\"plaintext\",\"name\":\"full_name\",\"is_required\":true}]},"
                + "\"validators\":{\"" + validators + "\":1}}");
            if (mode.equals("bad-field")) return field(opened, "code");
            var id = field(opened, "id");
            if (id.isEmpty()) throw new IllegalStateException("No input receipt: " + opened);
            while (true) {
                var reply = call("{\"op\":\"poll\",\"id\":\"" + id + "\",\"wait_ms\":200}");
                if (!field(reply, "code").isEmpty()) throw new IllegalStateException("Poll failed: " + reply);
                var reason = field(reply, "reason");
                if (!reason.isEmpty()) return reason + ":" + field(reply, "full_name");
                var validation = field(reply, "id");
                if (validation.isEmpty()) continue;
                if (!field(reply, "field").equals("full_name") || StateTransfer.number(reply, "index") != 0
                    || !field(reply, "full_name").equals(field(reply, "value"))) {
                    throw new IllegalStateException("Unexpected validation values: " + reply);
                }
                var wrong = verdict(id, "00000000-0000-4000-8000-000000000000", "true");
                if (!field(wrong, "code").equals("service-error")) {
                    throw new IllegalStateException("The wrong validation ID was accepted");
                }
                if (mode.equals("cancel-form")) {
                    call("{\"op\":\"cancel\",\"id\":\"" + id + "\"}");
                } else {
                    var accepted = verdict(id, validation, field(reply, "value").equals("Ada")
                        ? "null" : "\"Use Ada.\"");
                    if (!accepted.contains("\"is_validated\":true")) {
                        throw new IllegalStateException("The validation reply was refused: " + accepted);
                    }
                }
                if (!field(verdict(id, validation, "true"), "code").equals("service-error")) {
                    throw new IllegalStateException("A stale validation was accepted");
                }
            }
        }
    }

    public static void main(String[] args) throws Exception {
        if (args.length > 0 && args[0].equals("cli")) {
            for (int i = 1; i < args.length; i++) System.out.printf("[%s]", args[i]);
            System.err.print("Toy command diagnostic");
            System.exit(17);
        }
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
        var evalPark = Files.exists(root.resolve("eval-park"));
        var sessionServices = Files.exists(root.resolve("session-services"));
        try (var socket = SocketChannel.open(StandardProtocolFamily.UNIX)) {
            socket.connect(UnixDomainSocketAddress.of(args[0]));
            var in = new BufferedReader(new InputStreamReader(Channels.newInputStream(socket), StandardCharsets.UTF_8));
            var out = new BufferedWriter(new OutputStreamWriter(Channels.newOutputStream(socket), StandardCharsets.UTF_8));
            var saved = "AAEC/w==";
            var transfer = new StateTransfer(scratch);
            var service = "";
            String publicDescription = "";
            String lastViewEvent = "";
            var data = "unbound";
            Path extension = null;
            String looseEntry = null;
            Path sourceDirectory = null;
            long reverseID = 0;
            String line;
            while ((line = in.readLine()) != null) {
                var op = field(line, "op");
                var id = id(line);
                String value = "null";
                switch (op) {
                    case "hello":
                        value = "{\"protocol_version\":" + (mismatch ? 2 : 1)
                            + ",\"capabilities\":[\"check_source\",\"format_source\",\"prompt_sections\",\"migrate_state\""
                            + (System.getProperty("os.name").startsWith("Windows") ? "" : ",\"chunked_session\"")
                            + (evalPark ? ",\"eval_park\"" : "")
                            + (sessionServices ? ",\"session_services\"" : "")
                            + (field(line, "role").equals("extension")
                                ? ",\"call_owned_bus\",\"discover\",\"input_validators\",\"view_events\"" : "") + "]}";
                        break;
                    case "discover":
                        var snapshot = Path.of(field(line, "package_dir"));
                        testBoundary(snapshot, scratch);
                        var sourceDir = field(line, "source_dir");
                        if (!sourceDir.isEmpty()) testBoundary(Path.of(sourceDir), scratch);
                        var discoverEntry = field(line, "entry");
                        if (Files.readString(snapshot.resolve(discoverEntry)).endsWith(":from-resource")) {
                            Files.readString(Path.of(sourceDir).resolve("resource.txt"));
                        }
                        value = discover(snapshot, discoverEntry);
                        if (value == null) {
                            send(out, "{\"id\":" + id + ",\"error\":{\"code\":\"broken\",\"message\":\"Broken loose file.\"}}");
                            continue;
                        }
                        break;
                    case "bind":
                        extension = Path.of(field(line, "package_dir"));
                        if (field(line, "origin").equals("discovered")) {
                            looseEntry = field(line, "implementation");
                            testBoundary(extension, scratch);
                            var bindSource = field(line, "source_dir");
                            if (!bindSource.isEmpty()) {
                                sourceDirectory = Path.of(bindSource);
                                testBoundary(sourceDirectory, scratch);
                            }
                            value = "{\"bound\":[\"greet\"]}";
                            break;
                        }
                        value = "{\"bound\":[\"greet\"],\"grants\":[{\"path\":\"" + extension
                            + "\",\"mode\":\"read\",\"reason\":\"Read the greeting.\"}]}";
                        break;
                    case "call":
                        if (looseEntry != null) {
                            var answer = Files.readString(extension.resolve(looseEntry)).split(":", 2)[1];
                            if (answer.equals("from-resource")) {
                                answer = Files.readString(sourceDirectory.resolve("resource.txt"));
                                try {
                                    Files.readString(sourceDirectory.resolve("../outside.txt"));
                                    throw new IllegalStateException("Read outside the source directory");
                                } catch (IOException expected) { }
                            }
                            if (answer.equals("write-path")) {
                                answer = looseWrite(in, out, ++reverseID, field(line, "call"),
                                    sourceDirectory.resolve("../write/ready.txt").normalize());
                            }
                            if (answer.equals("host-shell")) {
                                answer = looseShell(in, out, reverseID + 1, field(line, "call"));
                                reverseID += 3;
                            }
                            if (answer.startsWith("access-")) {
                                var approved = requestAccess(in, out, ++reverseID, field(line, "call"));
                                answer = approved + ":" + System.getenv("LOOSE_TEST_ACCESS_ENV");
                            }
                            value = "\"" + answer + "\"";
                            break;
                        }
                        var greeting = Files.readString(extension.resolve("greet.txt"));
                        if (greeting.equals("relays")) {
                            var name = field(line, "name");
                            if (field(line, "target").equals("view_event") && field(line, "kind").equals("callback")) {
                                lastViewEvent = field(line, "view_id") + ":" + field(line, "node_id");
                            } else if (name.equals("last-event")) {
                                value = "\"" + lastViewEvent + "\"";
                            } else if (name.equals("open-view")) {
                                var reply = extensionHostCall(in, out, line, ++reverseID, "live",
                                    "{\"op\":\"open\",\"is_worker_listener\":true,\"view\":{\"title\":\"Relay view\","
                                    + "\"placement\":\"panel\",\"key\":\"relay\",\"nodes\":[{\"type\":\"button\","
                                    + "\"id\":\"go\",\"label\":\"Go\",\"action\":\"activate\"}]}}");
                                value = "\"" + field(reply, "view_id") + "\"";
                            } else if (name.equals("inline-open")) {
                                var reply = extensionHostCall(in, out, line, ++reverseID, "live",
                                    "{\"op\":\"open\",\"view\":{\"title\":\"Inline view\",\"nodes\":[{"
                                    + "\"type\":\"text\",\"id\":\"line\",\"text\":\"Before\"}]}}");
                                value = "\"" + field(reply, "view_id") + "\"";
                            } else if (name.startsWith("inline-")) {
                                var parts = name.split(":", 2);
                                var viewOp = parts[0].substring(7);
                                var payload = "{\"op\":\"" + viewOp + "\",\"view_id\":\"" + parts[1] + "\"";
                                if (viewOp.equals("patch")) {
                                    payload += ",\"patch\":{\"ops\":[{\"op\":\"set\",\"node_id\":\"line\","
                                        + "\"text\":\"After\"}]}";
                                }
                                var reply = extensionHostCall(in, out, line, ++reverseID, "live", payload + "}");
                                value = field(reply, "code").equals("service-error") ? "\"denied\"" : "\"ok\"";
                            } else {
                                var form = new FormRelay(in, out, line, reverseID);
                                value = "\"" + form.run(name) + "\"";
                                reverseID = form.sequence;
                            }
                            break;
                        }
                        if (greeting.equals("bus-receipt")) {
                            send(out, "{\"id\":" + (++reverseID) + ",\"op\":\"host_call\",\"call\":\""
                                + field(line, "call") + "\",\"service\":\"bus-subscribe\",\"payload\":"
                                + "{\"op\":\"open\",\"pattern\":\"test.bus\",\"scope\":\"global\"}}");
                            var reply = in.readLine();
                            if (field(line, "name").equals("wait")) Thread.sleep(60_000);
                            value = "\"" + field(reply, "id") + "\"";
                            break;
                        }
                        value = "\"" + (greeting.equals("probe-executables")
                            ? probeExecutables(field(line, "name")) : greeting) + "\"";
                        break;
                    case "bind_tools":
                        var added = field(line, "tool");
                        if (!added.isEmpty()) {
                            service = added;
                            publicDescription = line.contains("\"public_contract\"") ? field(line, "description") : "";
                        } else if (line.contains("[\"" + service + "\"]")) {
                            service = "";
                            publicDescription = "";
                        }
                        break;
                    case "bind_data":
                        data = field(line, "example");
                        break;
                    case "eval":
                        var block = field(line, "block");
                        var source = transfer.source(line, false);
                        send(out, "{\"event\":\"output\",\"block\":\"" + block
                             + "\",\"stream\":\"stdout\",\"data\":\"begin\"}");
                        var result = "42";
                        String stdout = "hello";
                        if (source.startsWith("chunk-") && !source.equals("chunk-restored")) {
                            transfer.mode = source.substring("chunk-".length());
                        }
                        if (source.startsWith("stale:")) {
                            send(out, "{\"id\":" + (++reverseID) + ",\"op\":\"host_call\",\"call\":\""
                                 + source.substring("stale:".length()) + "\",\"service\":\"" + service
                                 + "\",\"payload\":{}}");
                            result = "\"" + field(in.readLine(), "code") + "\"";
                        }
                        switch (source) {
                            case "chunk-restored": result = Integer.toString(transfer.restored); break;
                            case "crash": return;
                            case "garbage": send(out, "not JSON"); return;
                            case "fail":
                                send(out, "{\"id\":" + id + ",\"value\":{\"stdout\":\"\",\"settled\":true,"
                                    + "\"error\":{\"code\":\"block-failed\",\"message\":\"Block failed\"}}}");
                                continue;
                            case "worker-timeout":
                                send(out, "{\"id\":" + id + ",\"value\":{\"stdout\":\"partial\",\"settled\":false,"
                                    + "\"error\":{\"code\":\"timeout\",\"message\":\"The block exceeded its time limit.\"}}}");
                                return;
                            case "write-payload": stdout = "large-payload-".repeat(10_000) + "\\n"; break;
                            case "large-output":
                                for (int i = 0; i < 8; i++) {
                                    send(out, "{\"event\":\"output\",\"block\":\"" + block
                                         + "\",\"stream\":\"stdout\",\"data\":\"" + "żółw ".repeat(2000) + "\"}");
                                }
                                stdout = "";
                                break;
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
                            case "park-wait":
                            case "park-no-ack":
                            case "park-no-resume-ack":
                                result = timedHostCall(in, out, line, source, ++reverseID, service);
                                if (result == null) {
                                    stdout = "";
                                    result = "null";
                                }
                                break;
                            case "public-contract": result = "\"" + publicDescription + "\""; break;
                            case "worker-log":
                                System.err.println("Worker stderr marker");
                                // The host checks the log before this call returns.
                            case "tool-error":
                            case "tool":
                            case "unbound":
                            case "wrong-call":
                                var target = source.equals("unbound") ? "unbound" : service;
                                var call = source.equals("wrong-call") ? "other" : block;
                                send(out, "{\"id\":" + (++reverseID) + ",\"op\":\"host_call\",\"call\":\""
                                     + call + "\",\"service\":\"" + target + "\",\"payload\":{\"x\":7}}");
                                result = "\"" + field(in.readLine(), source.equals("tool-error") ? "code" : "value") + "\"";
                                break;
                            case "package-version":
                                stdout = Files.readString(root.resolve("version.txt"));
                                break;
                            case "data": result = "\"" + data + "\""; break;
                            case "set": saved = "ChQe"; break;
                            case "set-large": saved = "QUFB".repeat(350_000); break;
                            case "get": result = "\"" + saved + "\""; break;
                            case "pid": result = "\"" + ProcessHandle.current().pid() + "\""; break;
                        }
                        if (source.startsWith("host-call:")) {
                            var parts = source.split(":", 3);
                            var payload = new String(Base64.getDecoder().decode(parts[2]), StandardCharsets.UTF_8);
                            send(out, "{\"id\":" + (++reverseID) + ",\"op\":\"host_call\",\"call\":\""
                                 + block + "\",\"service\":\"" + parts[1] + "\",\"payload\":" + payload + "}");
                            result = in.readLine();
                        }
                        if (source.equals("get")) stdout = "restored:" + saved;
                        value = "{\"stdout\":\"" + stdout + "\",\"value\":" + result + ",\"settled\":true}";
                        break;
                    case "check_source":
                        value = switch (transfer.source(line, true)) {
                            case "invalid" -> "{\"problems\":[\"Use a valid form.\"]}";
                            case "repair" -> "{\"problems\":[],\"source\":\"set\"}";
                            default -> "{\"problems\":[]}";
                        };
                        break;
                    case "format_source": value = "{\"source\":\"formatted\"}"; break;
                    case "prompt_sections": value = "{\"core\":\"Rules\",\"capabilities\":\"Live capabilities\"}"; break;
                    case "capture_state": value = transfer.capture(saved); break;
                    case "capture": value = "{\"values\":{\"saved\":\"" + saved
                                     + "\"},\"inventory\":{\"saved\":\"bytes\"},\"omissions\":{}}"; break;
                    case "restore": saved = field(line, "saved"); break;
                    case "state_chunk": value = transfer.chunk(line); break;
                    case "migrate_state":
                        if (!field(line, "format_id").equals("old-toy")) throw new IllegalArgumentException("Bad format");
                        transfer.verify(line);
                        byte[] converted = null;
                        try (var zip = new ZipInputStream(Files.newInputStream(transfer.input))) {
                            for (var entry = zip.getNextEntry(); entry != null; entry = zip.getNextEntry()) {
                                if (entry.getName().equals("helpers.old")) converted = zip.readAllBytes();
                                else if (!entry.getName().equals("manifest.json")) {
                                    send(out, "{\"id\":" + id + ",\"error\":{\"code\":\"unknown_state_artifact\",\"message\":\"Unknown artifact.\"}}");
                                    converted = null;
                                    break;
                                }
                            }
                        } finally {
                            Files.delete(transfer.input);
                        }
                        if (converted == null) continue;
                        Files.write(transfer.output, converted);
                        value = "{\"size\":" + converted.length + ",\"digest\":\"" + StateTransfer.hash(converted) + "\"}";
                        break;
                    case "restore_state": saved = transfer.restore(line, saved); value = "{}"; break;
                    case "stop": return;
                    default: throw new IllegalArgumentException("Unexpected operation: " + op);
                }
                send(out, "{\"id\":" + id + ",\"value\":" + value + "}");
            }
        }
    }
}
