// Turn a PEM certificate bundle into a PKCS12 trust store.
//
// Written by vis-lang-clojure. Edits are lost: the extension rewrites this file
// whenever its content differs from the release it ships.
import java.io.BufferedInputStream;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.security.KeyStore;
import java.security.cert.Certificate;
import java.security.cert.CertificateFactory;
import java.util.Collection;

public class VisTrust {
    public static void main(String[] arguments) throws Exception {
        CertificateFactory factory = CertificateFactory.getInstance("X.509");
        Collection<? extends Certificate> certificates;
        try (InputStream in = new BufferedInputStream(Files.newInputStream(Paths.get(arguments[0])))) {
            certificates = factory.generateCertificates(in);
        }
        KeyStore store = KeyStore.getInstance("PKCS12");
        store.load(null, null);
        int index = 0;
        for (Certificate certificate : certificates) {
            store.setCertificateEntry("vis-" + index++, certificate);
        }
        Path target = Paths.get(arguments[1]);
        Path written = Paths.get(arguments[1] + ".part");
        try (OutputStream out = Files.newOutputStream(written)) {
            store.store(out, "changeit".toCharArray());
        }
        Files.move(written, target, StandardCopyOption.REPLACE_EXISTING);
        System.out.println(index);
    }
}
