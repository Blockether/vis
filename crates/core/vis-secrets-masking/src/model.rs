//! The candidate scorer: gradient-boosted trees over shape and context features.
//!
//! `bench/train.py` fits the trees on the dev split only and writes them between the
//! `model` markers.

#![expect(
    clippy::arithmetic_side_effects,
    reason = "counts are bounded by the candidate length, which fits in isize, so their sums cannot overflow"
)]
#![expect(
    clippy::cognitive_complexity,
    reason = "one pass over the value updates every byte counter; splitting it reads the value again per feature"
)]
#![expect(
    clippy::indexing_slicing,
    reason = "feature and tree indexes are constants below the array lengths, and byte tables have 256 entries indexed by a u8"
)]

/// Where a candidate came from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Family {
    /// A value assigned to a secret-like name: `.env`, YAML, JSON, TOML, INI.
    Assign,
    /// The password of a URL or connection string.
    Url,
    /// A password named in a sentence: "the password is ...".
    Prose,
    /// A command-line flag value: `--password x`, `mysql -px`.
    Cli,
    /// A long random token near a secret keyword.
    Generic,
    /// An HTTP header value: `Authorization`, `X-Api-Key`, `Cookie`.
    Header,
}

/// Context of a candidate, found by the rule that produced it.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Context {
    /// The rule family.
    pub family: Family,
    /// How strongly the name says "secret": 0 none, 0.5 weak (`key`, `auth`), 1 strong.
    pub key_strength: f32,
    /// The name also says the value is not the secret: `_length`, `_file`, `_url`.
    pub key_negative: bool,
    /// The value stands in quotes.
    pub quoted: bool,
}

/// Number of features.
pub const N: usize = 47;

/// Feature names, in order, for `bench/train.py`.
pub const NAMES: [&str; N] = [
    "entropy",
    "log_len",
    "short",
    "frac_digit",
    "frac_upper",
    "frac_lower",
    "frac_symbol",
    "classes",
    "hex_only",
    "hash_len",
    "uuid",
    "wordy",
    "placeholder",
    "repetitive",
    "path_url",
    "codeish",
    "key_strength",
    "key_negative",
    "quoted",
    "fam_assign",
    "fam_url",
    "fam_prose",
    "fam_cli",
    "fam_generic",
    "fam_header",
    "all_digits",
    "type_word",
    "has_space",
    "case_changes",
    "email",
    "version",
    "env_name",
    "bigram",
    "ident",
    "lower_word",
    "sql",
    "format_string",
    "file_ext",
    "name_match",
    "short_weak",
    "line_code",
    "line_markup",
    "code_ident",
    "code_punct",
    "non_ascii",
    "fixture_word",
    "stored_hash",
];

/// Features of one candidate.
#[derive(Clone, Copy, Debug)]
pub struct Features(pub [f32; N]);

// model: begin
/// Gradient-boosted trees fitted by `bench/train.py` on the train split and 3/4 of dev.
pub const BASE: f32 = -2.4071;
/// Feature, threshold and leaves of each tree of depth 3.
pub const TREES: [([u8; 7], [f32; 7], [f32; 8]); 60] = [
    (
        [32, 45, 8, 16, 28, 3, 0],
        [-0.1639, 0.5000, 0.5000, 0.7500, 0.3692, 0.0582, 3.2520],
        [
            0.5762, 1.3407, -0.1680, 0.5230, -0.2176, -0.0204, 0.0800, 0.8913,
        ],
    ),
    (
        [32, 0, 3, 5, 17, 32, 2],
        [-0.1639, 3.3822, 0.0582, 0.0576, 0.5000, 0.8276, 0.5000],
        [
            -0.1685, 0.2609, 0.5029, 0.0681, -0.1824, -0.2154, 0.1563, -0.1885,
        ],
    ),
    (
        [32, 13, 3, 15, 0, 32, 16],
        [
            -0.5701,
            0.5000,
            0.0582,
            0.5000,
            f32::INFINITY,
            0.8276,
            0.7500,
        ],
        [
            0.3230, -0.2075, -0.2555, -0.0000, -0.1657, -0.2104, -0.0966, 0.1771,
        ],
    ),
    (
        [32, 6, 3, 13, 7, 32, 0],
        [-0.1639, 0.1072, 0.0582, 0.5000, 3.5000, 0.8276, 2.7254],
        [
            0.2541, -0.2399, -0.1219, 0.2832, -0.1636, -0.2061, -0.1688, 0.1083,
        ],
    ),
    (
        [32, 2, 3, 4, 16, 28, 0],
        [-0.1639, 0.5000, 0.2796, 0.7290, 0.7500, 0.5505, 2.7254],
        [
            0.2089, -0.0851, -0.2535, 0.0309, -0.1840, 0.3809, -0.1591, 0.2744,
        ],
    ),
    (
        [32, 13, 3, 16, 0, 32, 16],
        [
            -0.5701,
            0.5000,
            0.0582,
            0.7500,
            f32::INFINITY,
            0.8276,
            0.7500,
        ],
        [
            0.0355, 0.1914, -0.2340, -0.0000, -0.1387, -0.1988, -0.0950, 0.1202,
        ],
    ),
    (
        [32, 15, 3, 0, 28, 32, 0],
        [-0.1639, 0.5000, 0.0582, 4.1063, 0.2792, 0.8276, 3.2520],
        [
            0.0734, 0.2023, -0.0667, -0.2581, -0.1314, -0.1951, -0.1037, 0.1089,
        ],
    ),
    (
        [32, 4, 3, 17, 0, 32, 16],
        [-0.9103, 0.7290, 0.0247, 0.5000, 3.3822, 0.8276, 0.7500],
        [
            0.1472, -0.1131, -0.2637, 0.1763, -0.1088, -0.1949, -0.0916, 0.0836,
        ],
    ),
    (
        [32, 6, 3, 13, 7, 28, 5],
        [-0.1639, 0.1072, 0.2547, 0.5000, 3.5000, 0.5505, 0.0576],
        [
            0.1133, -0.2306, -0.1561, 0.1427, -0.1588, 0.2683, -0.1274, 0.1898,
        ],
    ),
    (
        [32, 2, 3, 17, 39, 3, 16],
        [0.6809, 0.5000, 0.3155, 0.5000, 0.5000, 0.0247, 0.7500],
        [
            0.1043, -0.1396, -0.0757, -0.2255, -0.1869, -0.0853, -0.0027, 0.2948,
        ],
    ),
    (
        [32, 4, 3, 23, 0, 5, 5],
        [-0.9103, 0.7290, 0.0247, 0.5000, 3.3822, 0.9178, 0.7947],
        [
            0.1193, -0.0408, -0.2525, 0.1198, -0.1885, -0.0799, -0.0202, 0.2910,
        ],
    ),
    (
        [15, 2, 0, 23, 39, 32, 0],
        [
            0.5000,
            0.5000,
            4.8848,
            0.5000,
            0.5000,
            -1.7243,
            f32::INFINITY,
        ],
        [
            0.0916, -0.0635, -0.0792, -0.2024, -0.0161, -0.2006, -0.3157, -0.0000,
        ],
    ),
    (
        [32, 6, 3, 13, 28, 20, 1],
        [0.6809, 0.1627, 0.3155, 0.5000, 0.5505, 0.5000, 3.0850],
        [
            0.0687, -0.2277, -0.1878, 0.0066, -0.1489, 0.2027, -0.1032, 0.1911,
        ],
    ),
    (
        [16, 8, 23, 0, 18, 5, 18],
        [0.7500, 0.5000, 0.5000, 4.4054, 0.5000, 0.0576, 0.5000],
        [
            -0.1786, 0.0023, 0.1660, -0.2140, -0.1458, 0.1029, -0.2291, 0.0765,
        ],
    ),
    (
        [15, 17, 32, 16, 1, 0, 38],
        [
            0.5000,
            0.5000,
            -1.8958,
            0.7500,
            5.8703,
            f32::INFINITY,
            0.5000,
        ],
        [
            -0.0562, 0.0658, -0.1989, 0.1181, -0.0813, -0.0000, -0.2079, -0.1358,
        ],
    ),
    (
        [28, 2, 17, 15, 5, 23, 1],
        [0.4607, 0.5000, 0.5000, 0.5000, 0.8202, 0.5000, 6.4346],
        [
            0.0039, -0.1796, -0.1755, -0.0818, 0.1238, -0.0000, -0.1858, 0.1340,
        ],
    ),
    (
        [40, 17, 18, 38, 1, 20, 32],
        [0.5000, 0.5000, 0.5000, 0.5000, 6.0334, 0.5000, 1.5425],
        [
            0.0476, -0.2122, -0.1737, 0.1448, -0.1943, -0.0067, 0.0819, -0.1257,
        ],
    ),
    (
        [15, 16, 0, 1, 23, 32, 0],
        [
            0.5000,
            0.7500,
            4.8848,
            4.8825,
            0.5000,
            -1.7243,
            f32::INFINITY,
        ],
        [
            -0.1579, 0.0080, 0.0658, -0.1127, 0.0202, -0.1735, -0.2870, -0.0000,
        ],
    ),
    (
        [0, 5, 23, 8, 32, 16, 5],
        [3.3822, 0.0576, 0.5000, 0.5000, 0.9591, 0.7500, 0.1165],
        [
            -0.1889, 0.0549, 0.0257, -0.1150, -0.0769, 0.1407, 0.2257, -0.0677,
        ],
    ),
    (
        [45, 6, 4, 17, 4, 1, 0],
        [
            0.5000,
            0.1914,
            0.4492,
            0.5000,
            0.0948,
            4.8825,
            f32::INFINITY,
        ],
        [
            0.0336, -0.1207, -0.1895, 0.0121, -0.2265, -0.1163, -0.0089, -0.0000,
        ],
    ),
    (
        [3, 32, 5, 6, 7, 4, 6],
        [0.0247, 0.8276, 0.7947, 0.1210, 1.5000, 0.7290, 0.0824],
        [
            0.0547, -0.1459, -0.1266, -0.1816, 0.0221, -0.1887, -0.0227, 0.5059,
        ],
    ),
    (
        [2, 15, 45, 13, 1, 39, 0],
        [
            0.5000,
            0.5000,
            0.5000,
            0.5000,
            5.6864,
            0.5000,
            f32::INFINITY,
        ],
        [
            0.0323, -0.2318, -0.1359, -0.2597, -0.0441, -0.1774, -0.2213, -0.0000,
        ],
    ),
    (
        [45, 20, 1, 42, 32, 4, 6],
        [0.5000, 0.5000, 4.8825, 0.5000, -2.0809, 0.1700, 0.0824],
        [
            0.0056, -0.1759, 0.0646, 0.2796, -0.2139, -0.0801, 0.0414, -0.1650,
        ],
    ),
    (
        [12, 32, 0, 13, 3, 0, 0],
        [
            0.5000,
            0.9591,
            f32::INFINITY,
            0.5000,
            0.3155,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0290, -0.2066, -0.1130, 0.1273, -0.2437, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [16, 4, 23, 8, 8, 5, 18],
        [0.7500, 0.3097, 0.5000, 0.5000, 0.5000, 0.0576, 0.5000],
        [
            -0.1470, -0.0263, -0.0164, 0.2865, -0.1171, 0.0734, -0.1830, 0.0596,
        ],
    ),
    (
        [15, 38, 16, 13, 4, 0, 5],
        [0.5000, 0.5000, 0.7500, 0.5000, 0.4664, 3.9032, 0.8716],
        [
            0.0184, -0.2088, -0.2092, 0.0321, -0.1426, 0.0797, -0.1929, -0.0365,
        ],
    ),
    (
        [17, 45, 1, 6, 1, 8, 0],
        [0.5000, 0.5000, 5.8703, 0.2396, 4.4915, 0.5000, 4.4835],
        [
            0.0241, -0.1377, -0.2022, -0.0576, -0.1113, -0.3362, -0.0546, 0.1253,
        ],
    ),
    (
        [2, 41, 28, 6, 3, 11, 0],
        [
            0.5000,
            0.5000,
            0.5891,
            0.1072,
            0.6118,
            0.5000,
            f32::INFINITY,
        ],
        [
            0.0367, -0.0484, -0.0924, -0.3317, -0.1094, 0.0077, 0.1169, -0.0000,
        ],
    ),
    (
        [12, 16, 0, 4, 23, 0, 0],
        [
            0.5000,
            0.7500,
            f32::INFINITY,
            0.2447,
            0.5000,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            -0.0907, 0.0278, 0.0486, -0.0882, -0.2280, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [38, 15, 0, 16, 32, 0, 6],
        [
            0.5000,
            0.5000,
            3.9032,
            0.7500,
            -1.8958,
            f32::INFINITY,
            0.1072,
        ],
        [
            -0.0395, 0.0328, -0.0207, -0.1722, -0.2047, -0.0000, -0.1362, 0.2241,
        ],
    ),
    (
        [2, 4, 45, 40, 28, 33, 0],
        [
            0.5000,
            0.7290,
            0.5000,
            0.5000,
            0.1412,
            0.5000,
            f32::INFINITY,
        ],
        [
            0.0379, -0.0540, 0.1833, -0.1862, -0.1272, -0.0304, -0.1876, -0.0000,
        ],
    ),
    (
        [13, 17, 0, 32, 1, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            1.5425,
            5.8703,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0241, -0.0691, -0.1316, 0.0596, -0.1992, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [1, 7, 6, 6, 1, 0, 0],
        [
            8.4072,
            3.5000,
            0.0539,
            0.1914,
            3.9535,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            -0.0060, -0.1341, 0.2432, 0.0274, -0.3248, -0.0000, -0.0507, -0.0000,
        ],
    ),
    (
        [12, 45, 0, 20, 0, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.5000,
            3.7300,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0024, 0.1815, -0.1850, -0.0670, -0.2164, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [41, 42, 8, 13, 20, 0, 0],
        [
            0.5000,
            0.5000,
            0.5000,
            0.5000,
            0.5000,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0118, -0.1862, -0.1565, 0.0634, -0.0529, -0.0000, -0.2692, -0.0000,
        ],
    ),
    (
        [38, 27, 0, 15, 5, 0, 6],
        [
            0.5000,
            0.5000,
            3.9032,
            0.5000,
            0.3288,
            f32::INFINITY,
            0.1072,
        ],
        [
            0.0146, -0.1475, -0.0392, -0.1944, -0.1997, -0.0000, -0.1135, 0.1890,
        ],
    ),
    (
        [24, 1, 32, 28, 4, 1, 0],
        [
            0.5000,
            5.6864,
            0.6809,
            0.5505,
            0.3097,
            6.0334,
            f32::INFINITY,
        ],
        [
            -0.0097, 0.0736, -0.1339, 0.0014, 0.2042, 0.0614, -0.1139, -0.0000,
        ],
    ),
    (
        [12, 17, 0, 4, 8, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.7290,
            0.5000,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0166, -0.1067, -0.0502, -0.2413, -0.2026, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [2, 7, 18, 32, 3, 21, 39],
        [0.5000, 1.5000, 0.5000, 0.8276, 0.0247, 0.5000, 0.5000],
        [
            0.1921, -0.1526, -0.0852, 0.0123, -0.0735, -0.1913, 0.0160, -0.1659,
        ],
    ),
    (
        [13, 16, 0, 8, 23, 0, 0],
        [
            0.5000,
            0.7500,
            f32::INFINITY,
            0.5000,
            0.5000,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            -0.0773, 0.0387, 0.0436, -0.0886, -0.1812, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [6, 45, 4, 41, 0, 40, 0],
        [
            0.2396,
            0.5000,
            0.2088,
            0.5000,
            3.7300,
            0.5000,
            f32::INFINITY,
        ],
        [
            0.0128, -0.1976, -0.1775, -0.0471, -0.1620, -0.0407, 0.0856, -0.0000,
        ],
    ),
    (
        [1, 0, 5, 4, 23, 0, 0],
        [
            7.6864,
            3.3822,
            0.3130,
            0.1394,
            0.5000,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            -0.0010, -0.1265, 0.0585, -0.0197, 0.0580, -0.0000, -0.2531, -0.0000,
        ],
    ),
    (
        [46, 32, 0, 11, 33, 0, 0],
        [
            0.5000,
            0.9591,
            f32::INFINITY,
            0.5000,
            0.5000,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0070, 0.1567, 0.0282, -0.1355, -0.2838, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [13, 38, 0, 27, 16, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.5000,
            0.7500,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0105, -0.1519, 0.0605, -0.1941, -0.1730, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [2, 1, 28, 32, 0, 11, 6],
        [0.5000, 3.9535, 0.4427, 0.6809, 3.3822, 0.5000, 0.1502],
        [
            0.1321, -0.0444, -0.1291, 0.0062, -0.0862, 0.0168, 0.1366, -0.0762,
        ],
    ),
    (
        [15, 16, 16, 19, 23, 0, 1],
        [0.5000, 0.7500, 0.7500, 0.5000, 0.5000, 3.6763, 3.9535],
        [
            0.0188, -0.0880, 0.0415, -0.0715, -0.1192, 0.1075, -0.0759, -0.1881,
        ],
    ),
    (
        [12, 41, 0, 2, 3, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.5000,
            0.6118,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0139, -0.0471, -0.0245, -0.2241, -0.1893, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [6, 45, 4, 20, 0, 5, 0],
        [0.2396, 0.5000, 0.0948, 0.5000, 3.7300, 0.2617, 3.2520],
        [
            0.0035, 0.1412, -0.1617, -0.0360, -0.1798, -0.0880, -0.0392, 0.0911,
        ],
    ),
    (
        [17, 1, 1, 7, 3, 8, 6],
        [0.5000, 6.0334, 5.8703, 3.5000, 0.1101, 0.5000, 0.0321],
        [
            -0.0024, 0.0786, 0.1458, -0.1285, -0.0664, -0.2715, -0.0182, 0.1298,
        ],
    ),
    (
        [6, 6, 23, 32, 5, 3, 18],
        [0.1072, 0.0934, 0.5000, 1.0698, 0.7947, 0.2547, 0.5000],
        [
            0.0161, -0.0964, 0.0455, 0.3213, -0.0578, 0.0745, -0.1896, 0.0473,
        ],
    ),
    (
        [13, 46, 0, 4, 0, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.7290,
            f32::INFINITY,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0085, -0.0839, -0.2484, -0.0000, -0.1659, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [21, 12, 0, 38, 3, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.5000,
            0.0157,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0071, -0.1076, -0.0721, -0.2101, -0.1705, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [42, 16, 20, 5, 23, 3, 0],
        [
            0.5000,
            0.7500,
            0.5000,
            0.1165,
            0.5000,
            0.1527,
            f32::INFINITY,
        ],
        [
            0.0854, -0.0490, 0.0345, -0.0599, -0.1639, 0.0390, 0.0669, -0.0000,
        ],
    ),
    (
        [46, 13, 0, 6, 0, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.1072,
            f32::INFINITY,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0129, -0.0362, -0.1580, -0.0000, -0.2310, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [17, 4, 3, 40, 32, 32, 7],
        [0.5000, 0.7290, 0.2796, 0.5000, -2.0809, 0.8276, 2.5000],
        [
            0.0210, -0.0358, -0.1763, 0.0751, 0.0379, -0.1305, -0.1983, -0.0595,
        ],
    ),
    (
        [41, 2, 3, 28, 21, 0, 0],
        [
            0.5000,
            0.5000,
            0.6408,
            0.0978,
            0.5000,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.1056, 0.0007, -0.0334, -0.1880, -0.0223, -0.0000, -0.2079, -0.0000,
        ],
    ),
    (
        [26, 39, 32, 1, 0, 0, 0],
        [
            0.5000,
            0.5000,
            1.1669,
            5.6864,
            f32::INFINITY,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0132, -0.0374, -0.1561, -0.0000, -0.0334, -0.0000, -0.1657, -0.0000,
        ],
    ),
    (
        [13, 6, 0, 28, 4, 0, 0],
        [
            0.5000,
            0.2396,
            f32::INFINITY,
            0.6629,
            0.2088,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            -0.0005, 0.0783, -0.1098, 0.0738, -0.1546, -0.0000, -0.0000, -0.0000,
        ],
    ),
    (
        [32, 24, 3, 3, 4, 4, 28],
        [1.5425, 0.5000, 0.3155, 0.1211, 0.1152, 0.0163, 0.1926],
        [
            0.0309, -0.0159, -0.0463, 0.1845, -0.0420, -0.1766, -0.0966, 0.1490,
        ],
    ),
    (
        [21, 12, 0, 45, 3, 0, 0],
        [
            0.5000,
            0.5000,
            f32::INFINITY,
            0.5000,
            0.0402,
            f32::INFINITY,
            f32::INFINITY,
        ],
        [
            0.0063, -0.1065, -0.0688, -0.1966, -0.1566, -0.0000, -0.0000, -0.0000,
        ],
    ),
];
// model: end

/// Number of trees.
const T: usize = TREES.len();

/// Largest sum the trees from `k` on can still add: `REST_MAX[k]`.
const REST_MAX: [f32; T + 1] = {
    let mut r = [0f32; T + 1];
    let mut k = T;
    while k > 0 {
        k -= 1;
        let leaves = &TREES[k].2;
        let mut m = leaves[0];
        let mut j = 1;
        while j < 8 {
            if leaves[j] > m {
                m = leaves[j];
            }
            j += 1;
        }
        r[k] = r[k + 1] + m;
    }
    r
};

/// Trees between checks for an early reject.
const CHECK: usize = 8;

/// Margin of the trees: above 0 keeps the candidate. With `exact` false it stops as soon
/// as the remaining trees cannot lift the margin to 0, and returns that upper bound.
fn margin(f: &Features, exact: bool) -> f32 {
    // A power-of-two copy, so that indexing needs no bounds check.
    let mut x = [0f32; 64];
    x[..N].copy_from_slice(&f.0);
    let mut z = BASE;
    for (k, (feat, thr, leaves)) in TREES.iter().enumerate() {
        let go = |i: usize| usize::from(x[usize::from(feat[i & 7]) & 63] > thr[i & 7]);
        let i = 1 + go(0);
        let i = 2 * i + 1 + go(i);
        let i = 2 * i + 1 + go(i);
        z += leaves[(i - 7) & 7];
        if !exact && k % CHECK == CHECK - 1 && z + REST_MAX[k + 1] < 0.0 {
            return z + REST_MAX[k + 1];
        }
    }
    z
}

/// Probability that a candidate is a real secret.
pub fn score(f: &Features) -> f32 {
    1.0 / (1.0 + (-margin(f, true)).exp())
}

/// [`score`] for a scan: exact above the threshold of 0.5; below it, an upper bound
/// that may stop before the last tree.
pub fn decide(f: &Features) -> f32 {
    1.0 / (1.0 + (-margin(f, false)).exp())
}

const PLACEHOLDERS: &[&str] = &[
    "example",
    "xxxx",
    "your_",
    "your-",
    "yourpass",
    "changeme",
    "change_me",
    "placeholder",
    "redacted",
    "dummy",
    "<",
    ">",
    "${",
    "{{",
    "%(",
    "****",
    "...",
    "todo",
    "insert",
    "replace",
    "enter_",
    "enter-",
    "secret_here",
    "_here",
    "-here",
    "mask",
    "sample",
    "fake",
    "foobar",
    "password123",
    "secret123",
    "notreal",
    "not-a-",
    "not_a_",
];

const TYPE_WORDS: &[&str] = &[
    "true",
    "false",
    "none",
    "null",
    "nil",
    "undefined",
    "string",
    "str",
    "int",
    "bool",
    "boolean",
    "number",
    "required",
    "optional",
    "object",
    "any",
    "bytes",
    "text",
    "secret",
    "password",
    "passwd",
    "token",
    "default",
    "empty",
    "env",
    "self",
    "this",
    "value",
    "hidden",
];

/// Whether `v` refers to a value elsewhere: `${DB_PASSWORD}`, `{{ secret }}`, `$(cat f)`,
/// `%(pw)s`, `<your-token>`, `$TOKEN`.
pub fn is_reference(v: &[u8]) -> bool {
    let wrapped = |o: &[u8], c: u8| v.starts_with(o) && v.ends_with(&[c]);
    wrapped(b"${", b'}')
        || wrapped(b"{{", b'}')
        || wrapped(b"$(", b')')
        || wrapped(b"<", b'>')
        || (v.starts_with(b"%(") && v.len() < 40)
        || (v.len() > 1
            && v[0] == b'$'
            && v[1..]
                .iter()
                .all(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || *c == b'_'))
}

/// Whether `v` reads as a placeholder rather than a value.
pub fn is_placeholder(v: &[u8]) -> bool {
    let mut low = [0u8; 96];
    let n = v.len().min(low.len());
    for (d, s) in low.iter_mut().zip(v) {
        *d = s.to_ascii_lowercase();
    }
    hits(&low[..n]) & PLACEHOLDER != 0
}

/// Pattern groups of [`hits`].
const PLACEHOLDER: u8 = 1;
const SQL_WORD: u8 = 2;
const FORMAT: u8 = 4;
const FIXTURE: u8 = 8;
const CODE_WORD: u8 = 16;

/// All the substring lists, indexed by their first two bytes, so that one pass over a
/// text finds every group it contains.
struct Matcher {
    /// One bit per byte pair that starts a pattern: 8 KB, so the common miss stays in L1.
    any: Vec<u64>,
    start: Vec<u16>,
    pats: Vec<(&'static [u8], u8)>,
}

fn matcher() -> &'static Matcher {
    static M: std::sync::OnceLock<Matcher> = std::sync::OnceLock::new();
    M.get_or_init(|| {
        let mut pats: Vec<(&'static [u8], u8)> = Vec::new();
        for (list, g) in [
            (PLACEHOLDERS, PLACEHOLDER),
            (SQL, SQL_WORD),
            (FORMATS, FORMAT),
            (FIXTURE_WORDS, FIXTURE),
            (CODE_WORDS, CODE_WORD),
        ] {
            pats.extend(
                list.iter()
                    .filter(|p| p.len() >= 2)
                    .map(|p| (p.as_bytes(), g)),
            );
        }
        pats.sort_by_key(|p| (usize::from(p.0[0]) << 8) | usize::from(p.0[1]));
        let mut start = Vec::with_capacity((1 << 16) + 1);
        let mut at = 0;
        for k in 0..=(1usize << 16) {
            while at < pats.len()
                && ((usize::from(pats[at].0[0]) << 8) | usize::from(pats[at].0[1])) < k
            {
                at += 1;
            }
            start.push(u16::try_from(at).unwrap_or(u16::MAX));
        }
        let mut any = vec![0u64; 1024];
        for (p, _) in &pats {
            let k = (usize::from(p[0]) << 8) | usize::from(p[1]);
            any[k >> 6] |= 1 << (k & 63);
        }
        Matcher { any, start, pats }
    })
}

/// The groups of the patterns that `low` contains.
fn hits(low: &[u8]) -> u8 {
    let m = matcher();
    let mut out = 0;
    if low.iter().any(|&c| c == b'<' || c == b'>') {
        out |= PLACEHOLDER;
    }
    for p in 0..low.len().saturating_sub(1) {
        let k = (usize::from(low[p]) << 8) | usize::from(low[p + 1]);
        if m.any[k >> 6] & (1 << (k & 63)) == 0 {
            continue;
        }
        let (a, z) = (usize::from(m.start[k]), usize::from(m.start[k + 1]));
        for &(pat, g) in &m.pats[a..z] {
            if out & g == 0 && starts(&low[p..], pat) {
                out |= g;
            }
        }
    }
    out
}

/// Whether `hay` contains `needle`; a first-byte filter and an inline compare, since
/// both are short and a library call per window costs more than the compare.
pub(crate) fn contains(hay: &[u8], needle: &[u8]) -> bool {
    let Some((&first, rest)) = needle.split_first() else {
        return true;
    };
    if needle.len() > hay.len() {
        return false;
    }
    let last = hay.len() - needle.len();
    let mut i = 0;
    while i <= last {
        if hay[i] == first && starts(&hay[i + 1..], rest) {
            return true;
        }
        i += 1;
    }
    false
}

/// Whether `hay` starts with `p`, compared inline.
pub(crate) fn starts(hay: &[u8], p: &[u8]) -> bool {
    p.len() <= hay.len() && p.iter().zip(hay).all(|(a, b)| a == b)
}

/// Whether the value repeats itself or walks a sequence: `aaaa`, `1234`, `abab`.
pub fn is_repetitive(v: &[u8]) -> bool {
    if v.len() < 4 {
        return false;
    }
    let mut distinct = [false; 256];
    let mut kinds = 0;
    let (mut seq, mut same) = (0, 0);
    for (i, &b) in v.iter().enumerate() {
        if !distinct[usize::from(b)] {
            distinct[usize::from(b)] = true;
            kinds += 1;
        }
        if i > 0 {
            let d = i16::from(b) - i16::from(v[i - 1]);
            seq += usize::from(d == 1 || d == -1);
            same += usize::from(d == 0);
        }
    }
    kinds * 4 <= v.len().min(40) || (seq + same) * 10 >= (v.len() - 1) * 7
}

/// A count as `f32`.
#[expect(
    clippy::as_conversions,
    clippy::cast_precision_loss,
    reason = "f32 holds every count below 2^24 exactly; a larger count rounds by under 1e-7 of its value, far finer than any tree cut"
)]
fn count_f32(n: u32) -> f32 {
    n as f32
}

/// A length as `f32`; lengths past `u32::MAX` saturate.
fn len_f32(n: usize) -> f32 {
    count_f32(u32::try_from(n).unwrap_or(u32::MAX))
}

fn ratio(a: usize, b: usize) -> f32 {
    if b == 0 { 0.0 } else { len_f32(a) / len_f32(b) }
}

fn is_uuid(v: &[u8]) -> bool {
    v.len() == 36
        && v.iter().enumerate().all(|(i, b)| {
            if matches!(i, 8 | 13 | 18 | 23) {
                *b == b'-'
            } else {
                b.is_ascii_hexdigit()
            }
        })
}

/// Log2 probabilities of letter bigrams in English words, from the BIP-39 list.
fn bigrams() -> &'static [[f32; 26]; 26] {
    static T: std::sync::OnceLock<[[f32; 26]; 26]> = std::sync::OnceLock::new();
    T.get_or_init(|| {
        let mut count = [[1u32; 26]; 26];
        for w in include_str!("bip39_english.txt").lines() {
            for p in w.as_bytes().windows(2) {
                count[usize::from(p[0] - b'a')][usize::from(p[1] - b'a')] += 1;
            }
        }
        let total: u32 = count.iter().flatten().sum();
        let mut t = [[0f32; 26]; 26];
        for (row, c) in t.iter_mut().zip(&count) {
            for (x, &k) in row.iter_mut().zip(c) {
                let p = count_f32(k) / count_f32(total);
                *x = p.log2();
            }
        }
        t
    })
}

/// Mean log2 probability of the letter bigrams of `v` inside words, above uniform:
/// English words score about 4, random letters about 1, no bigrams 0.
pub fn bigram_score(v: &[u8]) -> f32 {
    let t = bigrams();
    let (mut sum, mut k) = (0f32, 0u32);
    for p in v.windows(2) {
        let (a, b) = (p[0], p[1]);
        if a.is_ascii_alphabetic()
            && b.is_ascii_alphabetic()
            && !(a.is_ascii_lowercase() && b.is_ascii_uppercase())
        {
            sum += t[usize::from(a.to_ascii_lowercase() - b'a')]
                [usize::from(b.to_ascii_lowercase() - b'a')];
            k += 1;
        }
    }
    if k == 0 {
        0.0
    } else {
        sum / count_f32(k) + 676f32.log2()
    }
}

const SQL: &[&str] = &[
    "select ", "insert ", "update ", "delete ", "create ", " from ", " where ", " table", " values",
];
const FORMATS: &[&str] = &["%s", "%d", "%v", "{}", "{0", "%(", "%1"];
const EXTENSIONS: &[&str] = &[
    "json",
    "yaml",
    "yml",
    "txt",
    "pem",
    "key",
    "crt",
    "cer",
    "cfg",
    "conf",
    "ini",
    "xml",
    "html",
    "js",
    "ts",
    "py",
    "rb",
    "go",
    "java",
    "png",
    "jpg",
    "sh",
    "env",
    "log",
    "md",
    "csv",
    "p12",
    "pfx",
    "jks",
    "der",
    "pub",
    "toml",
    "php",
    "cs",
    "properties",
    "db",
    "sqlite",
    "gpg",
    "asc",
    "zip",
    "gz",
];
const CODE_WORDS: &[&str] = &[
    "const ", "let ", "var ", "val ", "def ", "func ", "function", "return ", "new ", "private ",
    "public ", "static ", "final ", "string ", "int ", "void ", "import ", "class ", "assert",
    "if ", "else", "self.", "this.", "=>", "->", "::", "await ", "#define", "auto ",
];

/// Prefixes of a value that reads a setting or a variable: `process.env`, `self.`.
const CODE_PREFIXES: &[&str] = &[
    "process.env",
    "os.environ",
    "getenv",
    "env.",
    "env[",
    "secrets.",
    "config.",
    "settings.",
    "self.",
    "this.",
    "params",
    "request.",
    "req.",
    "args.",
    "options.",
    "vault:",
    "ref+",
    "values.",
    "lookup(",
    "var.",
    "data.",
    "local.",
    "module.",
];

/// Whether `line` reads as program code rather than configuration or a log.
pub fn is_code_line(line: &[u8]) -> bool {
    let end = line
        .iter()
        .rev()
        .find(|c| !c.is_ascii_whitespace())
        .copied()
        .unwrap_or(b' ');
    if matches!(end, b';' | b'{' | b'(' | b')') {
        return true;
    }
    let mut buf = [0u8; 96];
    let n = line.len().min(96);
    for (d, s) in buf.iter_mut().zip(line) {
        *d = s.to_ascii_lowercase();
    }
    hits(&buf[..n]) & CODE_WORD != 0
}

const FIXTURE_WORDS: &[&str] = &[
    "test", "demo", "foo", "bar", "baz", "qux", "quux", "dummy", "fake", "mock", "sample", "asdf",
    "qwerty", "abc", "xyz", "yyy", "zzz", "pwd", "pass1", "secret1", "letmein", "hunter2",
];

/// Whether the value reads like test data: `foo123`, `testpwd1`, `asdf`.
pub fn has_fixture_word(low: &[u8]) -> bool {
    hits(low) & FIXTURE != 0
}

/// Whether the value is a stored password hash or an encrypted blob, not the secret:
/// `sha1$salt$hash`, `md5:...`, `pbkdf2_sha256$...`, `{AQAAAB...}`.
pub fn is_stored_hash(low: &[u8]) -> bool {
    let algo = [
        "sha1$", "sha256$", "md5$", "md5:", "sha1:", "pbkdf2_", "bcrypt$", "argon2", "scrypt$",
        "{ssha}", "{sha}", "$2a$", "$2b$", "$2y$", "$1$", "$5$", "$6$",
    ];
    algo.iter().any(|a| low.starts_with(a.as_bytes()))
        || (low.starts_with(b"{aqaaab") && low.ends_with(b"}"))
}

/// Whether `line` is an XML or HTML element.
pub fn is_markup_line(line: &[u8]) -> bool {
    let t = line
        .iter()
        .position(|c| !c.is_ascii_whitespace())
        .map_or(&line[..0], |p| &line[p..]);
    t.starts_with(b"<")
        && t.get(1)
            .is_some_and(|c| c.is_ascii_alphabetic() || *c == b'/')
}

fn normalized<'a>(v: &[u8], buf: &'a mut [u8; 64]) -> &'a [u8] {
    let mut n = 0;
    for &c in v.iter().filter(|c| c.is_ascii_alphanumeric()) {
        if n == buf.len() {
            break;
        }
        buf[n] = c.to_ascii_lowercase();
        n += 1;
    }
    &buf[..n]
}

/// Whether the value repeats its name, or the name holds the value: `password: password`,
/// `api_key = API_KEY`.
fn name_match(v: &[u8], name: &[u8]) -> bool {
    let (mut a, mut b) = ([0u8; 64], [0u8; 64]);
    let v = normalized(v, &mut a);
    let name = normalized(name, &mut b);
    v.len() >= 3 && !name.is_empty() && (contains(name, v) || contains(v, name))
}

/// Compute the features of `v` in `ctx`. `name` is the name the value is assigned to
/// (may be empty) and `line` the line around it.
pub fn features(v: &[u8], ctx: &Context, name: &[u8], line: &[u8]) -> Features {
    features_in(v, ctx, name, is_code_line(line), is_markup_line(line))
}

// Byte properties for the one pass of [`features_in`].
const P_UPPER: u16 = 1;
const P_LOWER: u16 = 1 << 1;
const P_DIGIT: u16 = 1 << 2;
const P_HEX: u16 = 1 << 3;
/// Digits and `.-v_^~=><`.
const P_VERSION: u16 = 1 << 4;
/// Uppercase, digits and `_`.
const P_ENV: u16 = 1 << 5;
/// Letters, digits and `_`.
const P_IDENT: u16 = 1 << 6;
/// Lowercase, `-`, `_` and space.
const P_LOWER_WORD: u16 = 1 << 7;
/// `()`, `;`, `{}`, `?`.
const P_PUNCT: u16 = 1 << 8;
const P_SLASH: u16 = 1 << 9;
const P_VOWEL: u16 = 1 << 10;
/// Identifier bytes, `.` and `:`: a dotted member path.
const P_DOTTED: u16 = 1 << 11;

const PROPS: [u16; 256] = {
    let mut t = [0u16; 256];
    let mut i = 0;
    let mut c = 0u8;
    while i < 256 {
        let mut p = 0;
        if c.is_ascii_uppercase() {
            p |= P_UPPER | P_ENV;
        }
        if c.is_ascii_lowercase() {
            p |= P_LOWER | P_LOWER_WORD;
        }
        if c.is_ascii_digit() {
            p |= P_DIGIT | P_VERSION | P_ENV;
        }
        if c.is_ascii_hexdigit() {
            p |= P_HEX;
        }
        if c.is_ascii_alphanumeric() || c == b'_' {
            p |= P_IDENT | P_DOTTED;
        }
        if matches!(
            c,
            b'.' | b'-' | b'v' | b'_' | b'^' | b'~' | b'=' | b'>' | b'<'
        ) {
            p |= P_VERSION;
        }
        if c == b'_' {
            p |= P_ENV | P_LOWER_WORD;
        }
        if matches!(c, b'-' | b' ') {
            p |= P_LOWER_WORD;
        }
        if matches!(c, b'(' | b')' | b';' | b'{' | b'}' | b'?') {
            p |= P_PUNCT;
        }
        if matches!(c, b'/' | b'\\') {
            p |= P_SLASH;
        }
        if matches!(c, b'a' | b'e' | b'i' | b'o' | b'u' | b'y') {
            p |= P_VOWEL;
        }
        if matches!(c, b'.' | b':') {
            p |= P_DOTTED;
        }
        t[i] = p;
        i += 1;
        c = c.wrapping_add(1);
    }
    t
};

/// [`features`] with the line already classified: `code_line` by [`is_code_line`] and
/// `markup_line` by [`is_markup_line`]. One pass over the value computes the counts.
#[expect(
    clippy::too_many_lines,
    reason = "one pass fills every feature; splitting it would walk the value again"
)]
pub fn features_in(
    v: &[u8],
    ctx: &Context,
    name: &[u8],
    code_line: bool,
    markup_line: bool,
) -> Features {
    let n = v.len();
    let (mut digit, mut upper, mut lower, mut symbol, mut space, mut changes) =
        (0usize, 0usize, 0usize, 0usize, 0usize, 0usize);
    let (mut vowels, mut slashes, mut non_ascii) = (0usize, 0usize, 0usize);
    let mut all = u16::MAX;
    let mut any = 0u16;
    let (mut at, mut dot, mut colon) = (false, false, false);
    // `=>`, `->`, `::`, ` (`, ` %`.
    let (mut arrow, mut colons, mut space_open) = (false, false, false);
    let mut prev_case = 0u8;
    let mut prev = 0u8;
    // Entropy and repetition: byte counts in first-seen order, as [`entropy`] sums them.
    let short = n < 256;
    let mut counts = [0u8; 256];
    let mut seen = [0u8; 256];
    let mut distinct = 0usize;
    let (mut seq, mut same) = (0usize, 0usize);
    let bg = bigrams();
    let (mut bg_sum, mut bg_k) = (0f32, 0u32);
    for (i, &b) in v.iter().enumerate() {
        let p = PROPS[usize::from(b)];
        all &= p;
        any |= p;
        let case = if p & P_UPPER != 0 {
            upper += 1;
            1
        } else if p & P_LOWER != 0 {
            lower += 1;
            vowels += usize::from(p & P_VOWEL != 0);
            2
        } else if p & P_DIGIT != 0 {
            digit += 1;
            3
        } else {
            space += usize::from(b == b' ');
            symbol += 1;
            4
        };
        changes += usize::from(prev_case != 0 && case != prev_case);
        prev_case = case;
        slashes += usize::from(p & P_SLASH != 0);
        non_ascii += usize::from(b >= 0x80);
        match b {
            b'@' => at = true,
            b'.' => dot = true,
            b':' => {
                colon = true;
                colons |= prev == b':';
            }
            b'>' => arrow |= prev == b'=' || prev == b'-',
            b'(' | b'%' => space_open |= prev == b' ',
            _ => {}
        }
        if short {
            let c = &mut counts[usize::from(b)];
            seen[distinct] = b;
            distinct += usize::from(*c == 0);
            *c += 1;
        }
        if i > 0 {
            let d = i16::from(b) - i16::from(prev);
            seq += usize::from(d == 1 || d == -1);
            same += usize::from(d == 0);
            if prev.is_ascii_alphabetic()
                && b.is_ascii_alphabetic()
                && !(prev.is_ascii_lowercase() && b.is_ascii_uppercase())
            {
                bg_sum += bg[usize::from(prev.to_ascii_lowercase() - b'a')]
                    [usize::from(b.to_ascii_lowercase() - b'a')];
                bg_k += 1;
            }
        }
        prev = b;
    }
    let all_of = |m: u16| n > 0 && all & m != 0;
    let entropy_v = if short && n > 0 {
        let t = c_log2_c_table();
        let sum: f32 = seen[..distinct]
            .iter()
            .map(|&b| t[usize::from(counts[usize::from(b)])])
            .sum();
        let nf = len_f32(n);
        nf.log2() - sum / nf
    } else {
        entropy(v)
    };
    let repetitive = if n < 4 {
        false
    } else if short {
        distinct * 4 <= n.min(40) || (seq + same) * 10 >= (n - 1) * 7
    } else {
        is_repetitive(v)
    };
    let bigram = if bg_k == 0 {
        0.0
    } else {
        bg_sum / count_f32(bg_k) + 676f32.log2()
    };
    let letters = upper + lower;
    let classes = usize::from(digit > 0)
        + usize::from(upper > 0)
        + usize::from(lower > 0)
        + usize::from(symbol > 0);
    let hex = all_of(P_HEX);
    let mut buf = [0u8; 64];
    let ln = n.min(64);
    for (d, s) in buf.iter_mut().zip(v) {
        *d = s.to_ascii_lowercase();
    }
    let low = &buf[..ln];
    let wordy = letters >= 4
        && letters * 10 >= n * 9
        && ratio(vowels, lower.max(1)) >= 0.3
        && (upper <= 1 || upper == letters);
    let path_url = v.starts_with(b"/")
        || v.starts_with(b"./")
        || v.starts_with(b"~/")
        || (colon && contains(low, b"://"))
        || slashes >= 2 && !hex && classes < 4;
    let email = at && dot && !colon;
    let version = all_of(P_VERSION) && digit * 2 >= n;
    let env_name = n >= 3 && all & P_ENV != 0 && any & P_IDENT != 0 && v.contains(&b'_');
    let ident = n > 0 && !v[0].is_ascii_digit() && all & P_IDENT != 0 && letters > 0;
    let lower_word = all_of(P_LOWER_WORD);
    let groups = hits(low);
    let file_ext = dot
        && v.iter().rposition(|&b| b == b'.').is_some_and(|p| {
            p > 0
                && low.get(p + 1..).is_some_and(|x| {
                    !x.is_empty() && x.len() <= 10 && EXTENSIONS.iter().any(|e| x == e.as_bytes())
                })
        });
    let code_punct = any & P_PUNCT != 0 || arrow;
    let codeish = codeish_fast(v, low, all, digit, colons || space_open);
    let type_word = n <= 9 && TYPE_WORDS.iter().any(|w| low == w.as_bytes());
    let stored = matches!(
        low.first(),
        Some(b's' | b'm' | b'p' | b'b' | b'a' | b'{' | b'$')
    ) && is_stored_hash(low);
    let fam = |f| f32::from(u8::from(ctx.family == f));
    let flag = |b: bool| f32::from(u8::from(b));
    let f = [
        entropy_v,
        len_f32(n.max(1)).log2(),
        flag(n < 8),
        ratio(digit, n),
        ratio(upper, n),
        ratio(lower, n),
        ratio(symbol, n),
        len_f32(classes),
        flag(hex && n >= 16),
        flag(hex && matches!(n, 32 | 40 | 64 | 128)),
        flag(n == 36 && is_uuid(v)),
        flag(wordy),
        flag(groups & PLACEHOLDER != 0),
        flag(repetitive),
        flag(path_url),
        flag(codeish),
        ctx.key_strength,
        flag(ctx.key_negative),
        flag(ctx.quoted),
        fam(Family::Assign),
        fam(Family::Url),
        fam(Family::Prose),
        fam(Family::Cli),
        fam(Family::Generic),
        fam(Family::Header),
        flag(n > 0 && digit == n),
        flag(type_word),
        flag(space > 0),
        ratio(changes, n),
        flag(email),
        flag(version),
        flag(env_name),
        bigram,
        flag(ident),
        flag(lower_word),
        flag(groups & SQL_WORD != 0),
        flag(groups & FORMAT != 0),
        flag(file_ext),
        flag(!name.is_empty() && name_match(v, name)),
        flag(n < 8 && ctx.key_strength < 1.0),
        flag(code_line),
        flag(markup_line),
        flag(code_line && !ctx.quoted && ident),
        flag(code_punct),
        ratio(non_ascii, n),
        flag(groups & FIXTURE != 0),
        flag(stored),
    ];
    Features(f)
}

/// [`is_codeish`] from the facts of the one pass: `all` is the AND of the byte
/// properties, `pairs` whether `::`, ` (` or ` %` occur.
fn codeish_fast(v: &[u8], low: &[u8], all: u16, digit: usize, pairs: bool) -> bool {
    let Some(&first) = v.first() else {
        return false;
    };
    if matches!(first, b'$' | b'%' | b'@' | b'&' | b'*')
        && v.len() > 1
        && v[1].is_ascii_alphabetic()
    {
        return true;
    }
    if first == b'$'
        && v.len() > 3
        && (v[1].is_ascii_digit()
            || v[1..].starts_with(b"argon")
            || v[1..].starts_with(b"scrypt")
            || v[1..].starts_with(b"pbkdf"))
    {
        return true;
    }
    if first == b'(' || pairs {
        return true;
    }
    if matches!(
        low[0],
        b'p' | b'o' | b'g' | b'e' | b's' | b'c' | b'r' | b'a' | b'v' | b'l' | b'd' | b'm' | b't'
    ) && CODE_PREFIXES
        .iter()
        .any(|p| low[..low.len().min(32)].starts_with(p.as_bytes()))
    {
        return true;
    }
    let lead = v
        .iter()
        .take_while(|&&b| PROPS[usize::from(b)] & P_IDENT != 0 || b == b'.')
        .count();
    let has_call = lead > 0 && matches!(v.get(lead), Some(b'(' | b'['));
    // Without digits no segment can start with one.
    let dotted = all & P_DOTTED != 0 && v.iter().any(|&b| b == b'.' || b == b':') && digit == 0;
    has_call && first.is_ascii_alphabetic() || dotted
}

/// A password assigned to a password name that mixes letters, digits and symbols and
/// shows no sign of code, markup or a placeholder: kept even when the trees doubt it,
/// because memorable passwords (`Wolke7Kranich!`) are rare in the training data.
pub fn password_floor(v: &[u8], f: &Features, ctx: &Context) -> bool {
    const REJECT: [usize; 14] = [9, 10, 12, 14, 15, 17, 27, 29, 36, 38, 40, 41, 42, 45];
    const ALGORITHMS: &[&[u8]] = &[
        b"sha", b"md5", b"scram", b"bcrypt", b"argon", b"pbkdf", b"aes",
    ];
    if !matches!(
        ctx.family,
        Family::Assign | Family::Header | Family::Cli | Family::Prose
    ) || ctx.key_strength < 1.0
        || !(8..=64).contains(&v.len())
        || REJECT.iter().any(|&i| f.0[i] != 0.0)
        || f.0[46] != 0.0
        || v.contains(&b'\\')
    {
        return false;
    }
    let digit = v.iter().any(u8::is_ascii_digit);
    let letter = v.iter().any(u8::is_ascii_alphabetic);
    let symbol = v.iter().any(|c| !c.is_ascii_alphanumeric());
    let member = v
        .windows(2)
        .any(|w| w[0] == b'.' && w[1].is_ascii_uppercase());
    let mut low = [0u8; 64];
    for (d, s) in low.iter_mut().zip(v) {
        *d = s.to_ascii_lowercase();
    }
    let low = &low[..v.len()];
    // After `-p` or "the password is", mixed case and digits count as a password too.
    let mixed = v.iter().any(u8::is_ascii_uppercase) && v.iter().any(u8::is_ascii_lowercase);
    let spoken = matches!(ctx.family, Family::Cli | Family::Prose);
    digit
        && letter
        && (symbol || (spoken && mixed))
        && (symbol || !spoken || v.len() <= 32)
        && !member
        && !ALGORITHMS.iter().any(|a| contains(low, a))
}

/// Shannon entropy of `bytes`, in bits per byte.
pub fn entropy(bytes: &[u8]) -> f32 {
    if bytes.is_empty() {
        return 0.0;
    }
    if bytes.len() < 256 {
        // Short values: byte counts fit a 256-byte table, cheap to clear.
        let mut counts = [0u8; 256];
        let mut seen = [0u8; 256];
        let mut distinct = 0;
        for &b in bytes {
            let c = &mut counts[usize::from(b)];
            seen[distinct] = b;
            distinct += usize::from(*c == 0);
            *c += 1;
        }
        let t = c_log2_c_table();
        let sum: f32 = seen[..distinct]
            .iter()
            .map(|&b| t[usize::from(counts[usize::from(b)])])
            .sum();
        let n = len_f32(bytes.len());
        return n.log2() - sum / n;
    }
    // H = log2 n - (1/n) * sum c log2 c, over the distinct bytes only.
    let mut counts = [0u32; 256];
    let mut seen = [0u8; 256];
    let mut distinct = 0;
    for &b in bytes {
        let c = &mut counts[usize::from(b)];
        if *c == 0 {
            seen[distinct] = b;
            distinct += 1;
        }
        *c += 1;
    }
    let sum: f32 = seen[..distinct]
        .iter()
        .map(|&b| c_log2_c(counts[usize::from(b)]))
        .sum();
    let n = len_f32(bytes.len());
    n.log2() - sum / n
}

/// `c * log2(c)` for counts below 256.
fn c_log2_c_table() -> &'static [f32; 256] {
    static T: std::sync::OnceLock<[f32; 256]> = std::sync::OnceLock::new();
    T.get_or_init(|| {
        let mut t = [0f32; 256];
        for (c, x) in (0u16..).zip(t.iter_mut()) {
            let c = f32::from(c);
            *x = if c == 0.0 { 0.0 } else { c * c.log2() };
        }
        t
    })
}

/// `c * log2(c)`, from a table for small counts.
fn c_log2_c(c: u32) -> f32 {
    static T: std::sync::OnceLock<Vec<f32>> = std::sync::OnceLock::new();
    let t = T.get_or_init(|| {
        (0..1024u16)
            .map(|c| {
                let c = f32::from(c);
                if c == 0.0 { 0.0 } else { c * c.log2() }
            })
            .collect()
    });
    let fallback = |c: u32| count_f32(c) * count_f32(c).log2();
    usize::try_from(c)
        .ok()
        .and_then(|i| t.get(i))
        .copied()
        .unwrap_or_else(|| fallback(c))
}
