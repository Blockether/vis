// Run from apps/vis-tui with java -cp "$(clojure -Spath)" ../vis-tui-rs/bin/lanterna-zero-ranges.java.
class LanternaZeroRanges {
    public static void main(String[] args) throws ReflectiveOperationException {
        var type = Class.forName("com.googlecode.lanterna.UnicodeWidth");
        var startsField = type.getDeclaredField("RUN_STARTS");
        var flagsField = type.getDeclaredField("RUN_VALUES");
        var zeroField = type.getDeclaredField("ZERO_IN_GRAPHEME");
        startsField.setAccessible(true);
        flagsField.setAccessible(true);
        zeroField.setAccessible(true);
        var starts = (int[]) startsField.get(null);
        var flags = (short[]) flagsField.get(null);
        int zero = zeroField.getInt(null);
        int start = -1;
        for (int i = 0; i <= starts.length; i++) {
            boolean inRange = i < flags.length && (flags[i] & zero) != 0;
            if (inRange && start < 0) {
                start = starts[i];
            } else if (!inRange && start >= 0) {
                int end = i < starts.length ? starts[i] : 0x110000;
                System.out.printf("(0x%x, 0x%x),%n", start, end - 1);
                start = -1;
            }
        }
    }
}
