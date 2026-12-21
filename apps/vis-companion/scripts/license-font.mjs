import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

// Only these unmodified font files, never a general OFL exception.
const integrity = 'sha512-F32xpS2NsGYoQi2ADSkKTgpJj7ozajsGgDJ8woTnqjmIB+dxDIqImjl4pXZVEExu8UFZ2ndhmX18EBS/hdz3Lw==';
const pins = {
  'files/jetbrains-mono-cyrillic-ext-wght-italic.woff2': '1b53536573e8f2e886848fee9a53c278a8f92b02ac794a83437ad9277120df47',
  'files/jetbrains-mono-cyrillic-ext-wght-normal.woff2': '593ccd6fe36e299e151aeae4521be9bfe83ac487d96d7cdb44f50be4a04041c7',
  'files/jetbrains-mono-cyrillic-wght-italic.woff2': '8df3ca627bd8e1cb0e5414f7429fe7a2cf82732b0fc43f2d05bc2c471b64fcfc',
  'files/jetbrains-mono-cyrillic-wght-normal.woff2': 'd274604c40757f98f07df623a8b8fb5194508a6fa4f5413a7a107f09e3b7452a',
  'files/jetbrains-mono-greek-wght-italic.woff2': '9e1c1dd086c8aac0cdaee04d370711ad062750250fbf249b8b4b83ede5bb839a',
  'files/jetbrains-mono-greek-wght-normal.woff2': 'ee863198077f3093ffa81c072581cc4bd608a04e60a8a9c0b846396ce4f14109',
  'files/jetbrains-mono-latin-ext-wght-italic.woff2': '60652c78382d7e5021ce4c3ed8985fc41d8f3d1b1a3bedcec2a44ed8979fe5eb',
  'files/jetbrains-mono-latin-ext-wght-normal.woff2': '79bfdab9ba467e26eea4122e6f2567e188dd8a09a8c730d501fc487c4ab99c6e',
  'files/jetbrains-mono-latin-wght-italic.woff2': 'a8afa085e9ca5e53434e2ee918ba6b65c7dd4dda56509976b36591478c99d62e',
  'files/jetbrains-mono-latin-wght-normal.woff2': '18be452724bfdc236c074ca94a249a7f41a86752c7d04ab258ce9ed5651f6a7e',
  'files/jetbrains-mono-vietnamese-wght-italic.woff2': 'b156cfa6a1ae7f2a55d324d859f6e6054fcf4655282f0478fcca56cc404324e5',
  'files/jetbrains-mono-vietnamese-wght-normal.woff2': '2288795da89dd97e648954b96e22b4501bd85dfc453264460b252f888b582ca2',
  'index.css': '80d90ee9a29b8673c4dffdaf5589e98814295218d371a6227a9a91d563250f6f',
  'wght-italic.css': '2a508604325cf9c2870bee66035735599efe8785d308563469e64fe38fe72cd6',
  'LICENSE': '403581b69dac5cff4079205e01c6b467e56af449ecbd7247693ddb1baafa005b',
};
const hash = (bytes) => createHash('sha256').update(bytes).digest('hex');

export const fonts = {
  'node_modules/@fontsource-variable/atkinson-hyperlegible-mono': {
    label: 'Atkinson Hyperlegible Mono', version: '5.3.1',
    integrity: 'sha512-IH4JIbT3nCSfE59JmTNwR4WEixnvHmPDAWSO3v9hnamV4dn96418CjW1Y9YpaoqOH+TWZvbxxkaFflgfNlncCQ==',
    pins: {
      'LICENSE': '05327050630a640eb824c8fcb7de8b2e605600d8863e4f531ca7c348239916c6',
      'files/atkinson-hyperlegible-mono-latin-ext-wght-italic.woff2': '05c9dc1f015daa3e4773fc34385e689e9d2c6d2405d92efea3cd34f7ef21f952',
      'files/atkinson-hyperlegible-mono-latin-ext-wght-normal.woff2': '3fa1fa7e990377c87018d62f356cc42b8db39fd88cee5724431e9f0d63b7f32f',
      'files/atkinson-hyperlegible-mono-latin-wght-italic.woff2': '13db24b4da3f549a2c960880a5220a8a89df421737a62455fbd3c54e5114ca64',
      'files/atkinson-hyperlegible-mono-latin-wght-normal.woff2': '2706b1ee4f452e744ea91f7e4908cbde9c5d35521bf5ffffc71a382a2de89613',
      'index.css': 'e3ea3c19c4a9f5551dd0923d127549c9965523710bb29b8baf581450224ca785',
      'wght-italic.css': '0f3d5b9ee40a4ed51a1253b5829b3cb7df98eec3235d3bc31494ef55a4e65849',
    },
  },
  'node_modules/@fontsource-variable/atkinson-hyperlegible-next': {
    label: 'Atkinson Hyperlegible Next', version: '5.3.1',
    integrity: 'sha512-5WrRLGrLfPmNgLWayN2e5PF7VUk6UE9D1FhQ0QVWZJ4vvCyet5+4n0egqBYTtituEr6JGl/L3DUk2Rd11sl3uA==',
    pins: {
      'LICENSE': '474a034e99845062f661855caaa505880d0e9009deddc2727a92795eab374955',
      'files/atkinson-hyperlegible-next-latin-ext-wght-italic.woff2': 'c0c8da569118e5b2c17032c4f1d0e293271e478fb50d869aefd08fcffdf2042b',
      'files/atkinson-hyperlegible-next-latin-ext-wght-normal.woff2': '7dae0c6c66af1aec82e096186aeb1f0e6fa36ab8061ed65422f2b7daf4dd93f3',
      'files/atkinson-hyperlegible-next-latin-wght-italic.woff2': '4a5037bfaf6680f40147407407ec09fa42925774bde809a579283d27f9f08106',
      'files/atkinson-hyperlegible-next-latin-wght-normal.woff2': '18b2a1a39a2fa298b0ba5390aca68462669826c90925656f1c1f6796e0e1bbaf',
      'index.css': 'cd4fe0e14ff141852f3204f1617c2473c5a6051c2c675fe7be6e871171ff6d87',
      'wght-italic.css': '38695c47789441bb588e6a22cd20b555bdfcf4b2cb32e205ba5cad0d73550175',
    },
  },
  'node_modules/@fontsource-variable/dm-sans': {
    label: 'DM Sans', version: '5.3.1',
    integrity: 'sha512-0BcrkzE8zG/6tShi1iXIZ2HXRflTtgtKICxRGOOls/+oxrOhDRbDGdmHvRIe4DY6XcDVP6fukIQJGBSmNEygeg==',
    pins: {
      'LICENSE': '6fbd040a29c2037a765dfb9f2561e9965b5c95c6dcb5dce516089d63d5f17af7',
      'files/dm-sans-latin-ext-wght-italic.woff2': '6e646d2022808fb4532e77d38a9348e4dcf832796be2acc43a79052b60900db2',
      'files/dm-sans-latin-ext-wght-normal.woff2': 'a5d38fe99f930275684999b462c7123faa063d9e44e73b4b241723d884aa0f49',
      'files/dm-sans-latin-wght-italic.woff2': 'f1a235db5bcb8730707844188d35201ecdf63e56c5dcce97bab24a9c7066091d',
      'files/dm-sans-latin-wght-normal.woff2': '9fea608a947e67020c33cad9a6fe3d60c54119dfb8cff87768a8117a15ed7543',
      'index.css': 'b9646808e474208fc169a8f4b4be9c26bf21250e3becd384411cc50e2d3a77ae',
      'wght-italic.css': '8621b56151dcb6a69e6f72d8b1a207372b4f3e33ae3ca1108a009602a3980110',
    },
  },
  'node_modules/@fontsource-variable/fira-code': {
    label: 'Fira Code', version: '5.3.1',
    integrity: 'sha512-oAo260uOuppbU9jM3fHISk7EFMiV2Rl9s1Lfd5NGVS9yJIUAjdtraTTz1iCL/glrum7T8oWOuiqj2MnoSdBIrg==',
    pins: {
      'LICENSE': '126cd7bf732b86f42885f1fbf682e6aeea456672c7fdb99f2d557ec44e468a28',
      'files/fira-code-cyrillic-ext-wght-normal.woff2': '6d7c26d616350953ed751b3ba96aa1c2154b57e09effa463abb6005c2eb4b6ef',
      'files/fira-code-cyrillic-wght-normal.woff2': 'b0ea81e7827ccb1e8258b911e632b694e898fe15665fab3ed0d12bc565288a34',
      'files/fira-code-greek-ext-wght-normal.woff2': 'dc6cb5824a57bcf2be92811dfde22c8e3ad701a8f29bb1c9f82c7b2e64a52eb0',
      'files/fira-code-greek-wght-normal.woff2': '2f0318b51ce6418b00b597868aa877c93b272bfdbc419e404c2fece09f488cae',
      'files/fira-code-latin-ext-wght-normal.woff2': '801677342d1191c5e964719bbcb5834f5da3c39a00e1e1501f450b1379fcc116',
      'files/fira-code-latin-wght-normal.woff2': '771bf4b79a97fc005d12866168bd39d868a9dd3d5903008fe8b796723c8a56f4',
      'files/fira-code-symbols2-wght-normal.woff2': 'a0599035b56206d09bc1873c2a025c647f8fb5cd7c0921999aeff7435997eb7d',
      'index.css': '51a85c682740907af9af3c411ebc673211b91e66d2bf03032ec01f98798f57a6',
    },
  },
  'node_modules/@fontsource-variable/geist': {
    label: 'Geist', version: '5.3.1',
    integrity: 'sha512-s87HOQJ5W0CjbcUleorSPFCZHs/P8i/a3Pl/OWU6U0LAKJAY01HuwVe2JRshu0agZCQnuf8SYDZDp0RuBWN38w==',
    pins: {
      'LICENSE': '71609cbb5c78b5870d712eab73a31d76622635c6ed034ab5cee3b9ecbda8685f',
      'files/geist-cyrillic-ext-wght-italic.woff2': '7ae5a4ec8cf9da15fd436da33f69143f49843553df5a286c0836d0fdb6e01a77',
      'files/geist-cyrillic-ext-wght-normal.woff2': '2317fa4bb293c9c0b110e18315d529235c47a0ddd3338cea3d8c7955e927899e',
      'files/geist-cyrillic-wght-italic.woff2': 'a7684bfc9a77331f2a59560c61b2a6ecf11482570b3a6d61bf869dca1c91c530',
      'files/geist-cyrillic-wght-normal.woff2': '6894439694946a589d157ece003086960a6a4013d74a813dab7602efdb3d8c09',
      'files/geist-latin-ext-wght-italic.woff2': '56dc9ac98e3fc45e7ee487d03ee205b35858c672f2e15053eabbb119c0bc1e74',
      'files/geist-latin-ext-wght-normal.woff2': '824f485b5d26e2f2da3c2b236132ece1bc8e4e43373452950bb0e40548b4313f',
      'files/geist-latin-wght-italic.woff2': '9b10496762af92659f3b05d2b084b0c8f962c3ecdf637aa764e3b7fd17f5acaf',
      'files/geist-latin-wght-normal.woff2': '19f9c92546aa300c312235e3125af1b81394d8db9a4bc4a425cd5b641d2d54e1',
      'files/geist-vietnamese-wght-italic.woff2': '99ee2cf053a2cc9d13dfc95f0d0c8607a783aa3a8bed701ea7a48b6fb1a554ba',
      'files/geist-vietnamese-wght-normal.woff2': '8fa40e5d248247735eb97a0bd593b8852440430600d6ba01364c31fe0abc1fe1',
      'index.css': '97fe28a6688629d5a016347a47282efabffc85e5dd49bd953217d048e47c6872',
      'wght-italic.css': '4b61776086b59ad5b90b80c2eadf55d65511c7e6cfb88cee40841663caaae797',
    },
  },
  'node_modules/@fontsource-variable/geist-mono': {
    label: 'Geist Mono', version: '5.3.1',
    integrity: 'sha512-v56FPkAweNYp/9XlfU2pTs+8nDAKDuP8VGyXty/95BDJjEuGftAY7sWQ58C7iQF2MXM4rL2zGlpzPDIEGJWebw==',
    pins: {
      'LICENSE': 'cc815ed4fc045f0e991abb10395b7932bd028c6a067deb13316d6002105074e6',
      'files/geist-mono-cyrillic-ext-wght-italic.woff2': '47b2fca08456adbd8ec9f24ba858590ad7c6587780721f38fa50dfc22debb4a3',
      'files/geist-mono-cyrillic-ext-wght-normal.woff2': 'cd8800999070b729e1cc0bf7a48da6c3ac096a044251171b9a7574b56d96d4b4',
      'files/geist-mono-cyrillic-wght-italic.woff2': '0bed200c47f591ab28726d1a9c1d3b53a4423713c13f5b37b108258ef22eafb1',
      'files/geist-mono-cyrillic-wght-normal.woff2': '4866787fc952dbdbd591d6923d67bc21c2d894b93f34ab69d0cdf25d47bfb2df',
      'files/geist-mono-latin-ext-wght-italic.woff2': 'cde10355ce14bb325e89af19c7609fac1fe90ea741f03a278cb3a11b02fe7f1a',
      'files/geist-mono-latin-ext-wght-normal.woff2': '1a189eb997c3e2ece68373e387afaec9e8617424186c4b1ab3cff7c54ba6223b',
      'files/geist-mono-latin-wght-italic.woff2': '7842d88c32207514dd03ddb9abc6c84b032d6fef58af1177e0b23f6554c80c75',
      'files/geist-mono-latin-wght-normal.woff2': '684ad5b531f81d43c1e8c7038262d5db7cdc1f68006e04d6c7769efa8d33c8cc',
      'files/geist-mono-symbols2-wght-italic.woff2': '843d268e53ace9884d5545ac568b5f78ff3279c66e99310eefc88832b79092a7',
      'files/geist-mono-symbols2-wght-normal.woff2': '5bb66d8319ba1602bb2eb67dce8d79c2b4687be8ce183a0574433e949b3c60ad',
      'files/geist-mono-vietnamese-wght-italic.woff2': '4bd36114d6f41400b15b436589cf95b5ccafdc4aa98d640f72a99ccb1516a663',
      'files/geist-mono-vietnamese-wght-normal.woff2': 'd39b60889a94a527a7f73c7988a2d6efb6c081614aef683b0b386c02d74c2175',
      'index.css': 'bdae3b9d0a316181ab042c8f6c94f63a7510ea9160740d45deccd253015d1e65',
      'wght-italic.css': '2a8243c19183eecb4dea0d06d2c78e9de84432098b8844f8806955c0f47667a5',
    },
  },
  'node_modules/@fontsource-variable/manrope': {
    label: 'Manrope', version: '5.3.2',
    integrity: 'sha512-j5bkPIJfdCdwLbeqxTn+/eCWEA5MYDC47nQTQI55OaXT6JfjjeHZpSkFpVsEVHaZC9DU63RITWnw0UDoro6raw==',
    pins: {
      'LICENSE': '638bcd49dc65d44e9b7c427147ace7929dce7f1b51ea36c841c00c1fd500df21',
      'files/manrope-cyrillic-ext-wght-normal.woff2': '3c09135e88bbfcd848e99be137710afbb615a8d9a73c5c48e6cb0245a162af1d',
      'files/manrope-cyrillic-wght-normal.woff2': '447c49583b1b735cc6f566151db1d24354cec41076c55dd98455cfbde9e806c1',
      'files/manrope-greek-wght-normal.woff2': 'e507c109c31789b33994646b457ee288639324516357250607c9b1398186e069',
      'files/manrope-latin-ext-wght-normal.woff2': '2f7335119075b2079f1d882530bbc18728461612bf90743203d73a74a48f4d9b',
      'files/manrope-latin-wght-normal.woff2': '8c2def024c1bf31aacf3624ae3c4d701269b4ec3dc765c04830839f0d36b2d9e',
      'files/manrope-vietnamese-wght-normal.woff2': 'dbf64d973b3987844df30992c93f47d24ac8935ee8c9b1e320942aeb1b367703',
      'index.css': 'b52aeb16f0a2a14b9ad3d2c2336bf013f4db98d715447a57e5596b12e710dd53',
    },
  },
  'node_modules/@fontsource-variable/nunito': {
    label: 'Nunito', version: '5.3.1',
    integrity: 'sha512-u19JtI1Qw2Hn0875WF1a3ggiLj+hy5pgS+/JDuYOh/YpzK9cOa4M+DyIWXveA23BMaPKXzacelgz7RSswOXjPQ==',
    pins: {
      'LICENSE': '40991bfa02ac620aae16dc527f3c47765a25e43f270d4c301ee6ab663a8d9015',
      'files/nunito-cyrillic-ext-wght-italic.woff2': '7bb33d04b499eb6d160193f0f0785efe87242622dea82da94ecb22884fc86a74',
      'files/nunito-cyrillic-ext-wght-normal.woff2': '88985ca614d50fbe06bf527b0d67703d01cab729d744e41c1b5b6bf67c3a08e5',
      'files/nunito-cyrillic-wght-italic.woff2': '2c394b5d3bc6aa00dd6917458909e85191dcd675026459fdddde520bf5ee3bf7',
      'files/nunito-cyrillic-wght-normal.woff2': '63b14e3ef0966785438b8947380dfbcad178cbd3c6a5ed2172672ca0d8b839ac',
      'files/nunito-latin-ext-wght-italic.woff2': '1bb48a49c837d76a727223515b78eb2a14eaab783563be84b0718f338c56c846',
      'files/nunito-latin-ext-wght-normal.woff2': '2c8d792869818ecb253a46bc3c63c7013df7aac2f69291c3c85e5cdc94160960',
      'files/nunito-latin-wght-italic.woff2': '6cfcc3786d5ba3b5c3a41797f95272e57f4290ccbd283a4bfd0033a3d857e64c',
      'files/nunito-latin-wght-normal.woff2': 'ba344451eab25b217a165363b1982048a5e5830a0daf36577973955a04cac793',
      'files/nunito-vietnamese-wght-italic.woff2': 'fb4c0da3e125b17df2084372aada7b53b56d86116e0080183688261c7fb4ea5b',
      'files/nunito-vietnamese-wght-normal.woff2': '61e5958cf3c731423456b31739aa454317ea3bdcb205dd87090e94f632c3642b',
      'index.css': '11182559b7333152dba628b61a4664b0b8419018011988b102cf49df9ab532f0',
      'wght-italic.css': '7a36ab8883870aa47e47b8ffe5fc4f8b5c9d87cfb8bbd1496d9be857b464405b',
    },
  },
  'node_modules/@fontsource-variable/rubik': {
    label: 'Rubik', version: '5.3.1',
    integrity: 'sha512-PfzyMlMNqx6JblIFiSv8p3YqDWubKu3HlriB5fy9R+GxsOJw7hUkxoDXxvewPhPmHW6DhIEVLvP+tJyk+cvCIA==',
    pins: {
      'LICENSE': '46a250495a963b0b84f2736c0185d0e3af8df9d23427bd425b92a8ece020283c',
      'files/rubik-arabic-wght-italic.woff2': 'd64df39f7e37d0cfbfa2cbbc6c534d485273bb4d59c51dcfe5878b83e9e05764',
      'files/rubik-arabic-wght-normal.woff2': 'f5052e4870bf211fc22df5b85e791a292a77b9baef8cef1dc5a8e62a783ea1e0',
      'files/rubik-cyrillic-ext-wght-italic.woff2': '86b49c65aab61a0aa22e180c532c038f01cae4f1fc06a0801ddbb3c06ae10ce5',
      'files/rubik-cyrillic-ext-wght-normal.woff2': '35e30483bb79be6fd8de0fec4e038fda9e637fc7337f6ff61418c7d08077878b',
      'files/rubik-cyrillic-wght-italic.woff2': 'e9f7ede725761fea79102f5256a581eb4693dbaff21e61db15974eec2dfb226a',
      'files/rubik-cyrillic-wght-normal.woff2': 'bdb2b33ab916e9e7b42edb61f8aea5f5dd83ad773d6ee4e9b55665daf8954ce8',
      'files/rubik-hebrew-wght-italic.woff2': '8f5e07ecc6ab0058087b174d3275528bee0418a3f01204f5082552a3f020dc0e',
      'files/rubik-hebrew-wght-normal.woff2': '197b6dbe5c6bec7276c59b02d70a16ee6acd44322fc2f8d0226c07f8d57976c2',
      'files/rubik-latin-ext-wght-italic.woff2': '51999fc7e45d93d8d34d3c0f1c32e58f85ae6e69d8dfb700771062e5c3945e49',
      'files/rubik-latin-ext-wght-normal.woff2': '09472f217ad1ebb61a7669cf532f9f2f80685e07652ee862fde9a79665aef479',
      'files/rubik-latin-wght-italic.woff2': '4d9f552c4b0a7f02f231e56198d80aed8550bdfb7e7541260b2b20455b14fb88',
      'files/rubik-latin-wght-normal.woff2': '691cd1d9b4c0cdf31a1dcf04259c86f92c85e69f6622abab7964d81e36890691',
      'index.css': '5c5ce7a83a10034b877db7b8f1080abbbf84329beb192163dbbf02419c442f8b',
      'wght-italic.css': '5de96985f21918fbdf6caf26a64daff38d05cafddc1f844489afd05915461514',
    },
  },
  'node_modules/@fontsource-variable/schibsted-grotesk': {
    label: 'Schibsted Grotesk', version: '5.3.1',
    integrity: 'sha512-DGwLap+tg8ssTRMU7ih/qbg9HKKWTe9AXGTbrJS9ikk/6YWUpSSiWPhTK0DpaQoTAuMlPoJEmn9RKP7fioBgSQ==',
    pins: {
      'LICENSE': '15222412a95d70042e66e79bfb3b985653e0693e4d41703bc131bee9c5aa1aa7',
      'files/schibsted-grotesk-latin-ext-wght-italic.woff2': '30f8012bb4c18faf4ab50cfe0a0ff11d5a7b89d9cb27acd73d84afa15444050a',
      'files/schibsted-grotesk-latin-ext-wght-normal.woff2': 'ee9eeb232cc1fe7979dad813a570f4b19f1eb4496daf56c94ec9de63abdb2936',
      'files/schibsted-grotesk-latin-wght-italic.woff2': '4c72510c1a185a7b7ae2c9e402fbe531a58b74c95f4d2450f4d58482213c65f7',
      'files/schibsted-grotesk-latin-wght-normal.woff2': '4c8b93f431d462c696e12b9d6a033feb3394d36e66e781357c496b95d8a75e05',
      'index.css': 'bc3bbf9f88ec14e981bed2e1e0edd1387dcbbcf7a4dddd350470bc1fd174996c',
      'wght-italic.css': '9c8398cfd593d8a45f0f4419d9ab1555f38a2a8e6ada2103aa796a658f62edf6',
    },
  },
  'node_modules/@fontsource/dm-mono': {
    label: 'DM Mono', version: '5.3.1',
    integrity: 'sha512-yoXra+9ITIeHYnFfAxL99LyS3kbDsELwTDeO4V4S9NejRdZotGggEz40tr/a6zg0CO/pvLqw1FoySRgicng6Wg==',
    pins: {
      '400-italic.css': 'b61de059089e0608f0bab2c5f1323ab1a0aa9b9493dc724db707ed1000fecd48',
      '400.css': '28b1b2f37484975848df75eb1d15a23244faa2bbc209871eb314dd762050e20e',
      '500.css': 'ef68a5e1d65acee6252509a0b2ed73762c9f40599d133a66a399f3b9aa643261',
      'LICENSE': 'd2766c396a8534cba53340f8af2037749b6a0a1dd3587348c917a70e779d2e32',
      'files/dm-mono-latin-400-italic.woff': 'b8116c3fe0e13b13ddd3b3aa8d20df615be19eea794675966cf0fc157b125095',
      'files/dm-mono-latin-400-italic.woff2': '350b68680c016cf06d06516eeaebf341979b250cd023b0d35a795e62f6f471fd',
      'files/dm-mono-latin-400-normal.woff': '1736dbec4c2da8403e7cf80523dbe77b00bff5fe9b3c0f2a953032ad5d84869a',
      'files/dm-mono-latin-400-normal.woff2': 'e1896b13b2b1bb112fac2f9571bd6c40e118746e77a4511edbf43fbb41bf3e1e',
      'files/dm-mono-latin-500-normal.woff': 'f9fbeef336ab52ff50c455d34ba361b686d4dc5f32b17e4ac5181606ff132e6b',
      'files/dm-mono-latin-500-normal.woff2': '9964608a849396bd00c4bfd7034afe03486469dcf20b4f6b8cbdfdd310369951',
      'files/dm-mono-latin-ext-400-italic.woff': '48531f4f9bc642e210bcb7cc695794d1deca21f82da1972c795fa306be78e75a',
      'files/dm-mono-latin-ext-400-italic.woff2': '58f35f8c336e13598f5614df3c9c4b8531e7aa5844f791de0f48b34e18d60cf2',
      'files/dm-mono-latin-ext-400-normal.woff': '5357dcba4e325c781acf79d15fd21f740f4abb7ca3f0fad88af774bd94a74e78',
      'files/dm-mono-latin-ext-400-normal.woff2': 'a52e19ebe0398c9c0f8fa28a0c5e9a6bc324f35d9f0881c9aa407d10af447175',
      'files/dm-mono-latin-ext-500-normal.woff': '244d27dd594826258c14fcfcc786e72af979448594887ff2c3f9553ab2f282a1',
      'files/dm-mono-latin-ext-500-normal.woff2': '8711f938c3f04f91e35ae64ebc7f2eecd800d2ae1c3542f6c837c758a50422f5',
    },
  },
  'node_modules/@fontsource/ibm-plex-mono': {
    label: 'IBM Plex Mono', version: '5.3.2',
    integrity: 'sha512-FTiS2Eikv25AeMo5qslJhEAV4VWzREQE37VzgXCd3ekccNCGaegEhJdj+rPTvAIxNbshImF1GzOcLFQR9d6T/w==',
    pins: {
      '400-italic.css': 'bccacc0ccebcd105eca5cf7d7474f067f0d2acfeefccac5139f24cd55cdcb167',
      '400.css': '42586a4378ffc635d617a462e03f23971f835140c4454c642ced97705cdf2f29',
      '600.css': 'ddbba71e631220740c0c41cb44c67445ee42876ab72ae0d4a4c5bb27379ff17d',
      'LICENSE': '23b0a9d0c6d3f140a0b77e483c5cfa6bba574325ef5cb189ed9f2fec4884533f',
      'files/ibm-plex-mono-cyrillic-400-italic.woff': '639fc9e3541a9bbe42da0b0951741cac2f099276655f94833fea2ac8990f7384',
      'files/ibm-plex-mono-cyrillic-400-italic.woff2': 'aa23ecdaa2b296bad768fe947d761d089596bfda2c60d580f5f7be18111a2c76',
      'files/ibm-plex-mono-cyrillic-400-normal.woff': '0009eef723a2043b97e8af72f4630c24c4e424fbaa279cd9c679053aef6274e3',
      'files/ibm-plex-mono-cyrillic-400-normal.woff2': '1431edf60f08a3d3c88c83a2919cfce1b53149939375adb2ac4f587efeed80af',
      'files/ibm-plex-mono-cyrillic-600-normal.woff': 'ce5a5f06c6debf8f8034af3693899c0b27ae752782aeb0191d16fc8874d8d888',
      'files/ibm-plex-mono-cyrillic-600-normal.woff2': '8789b11d9afc3f686c023ed7ff411f7f3bc838be0b0933685cfb278313cf7e78',
      'files/ibm-plex-mono-cyrillic-ext-400-italic.woff': '866c38ca65cd860566d9284b27a7c4d78fa59e1647f803233e6779ff81d37fb1',
      'files/ibm-plex-mono-cyrillic-ext-400-italic.woff2': 'a0b3b8cbe5a516e75f8e98305a0c7062adaddb791f6ed3bd15665e95ff8fec71',
      'files/ibm-plex-mono-cyrillic-ext-400-normal.woff': '0e4a2393e8ed3185ae300e4a202b6d9149d47d8a0e5bb8f1d1db33e76b86ecd1',
      'files/ibm-plex-mono-cyrillic-ext-400-normal.woff2': 'f8c22ec1804bd6966b70f43ac7c327025645b4c09597117fca2a5a6c750106fe',
      'files/ibm-plex-mono-cyrillic-ext-600-normal.woff': 'd17413b646f918a8b52316b1bc909068b90687a638fbf7fecc5653b870c7714a',
      'files/ibm-plex-mono-cyrillic-ext-600-normal.woff2': '83109cdd4f8665b475dfc11d61bd44da328bf7e6eab3d3953d39c49b1b9f6015',
      'files/ibm-plex-mono-latin-400-italic.woff': 'fc5b331fe49000cde47301ff86db48b7ec3f92c3ff1effdf8b69dcf3e032f8e1',
      'files/ibm-plex-mono-latin-400-italic.woff2': '8d151e9318acda67b8177ea35aa3f9e35f030aaa3c3c09b5028c32891a881548',
      'files/ibm-plex-mono-latin-400-normal.woff': '57650dc92f3665d38e6090ee3bd94d083add53a2e8f54eb7d7c89bad63b2c578',
      'files/ibm-plex-mono-latin-400-normal.woff2': '7ced53420784c93cecccb7c27237594f0e41e5a7990581565f0aef8eda9e9d2f',
      'files/ibm-plex-mono-latin-600-normal.woff': '198ac0b75267ffb7500de1639a7b2541a39738eb445e0ce56339c4292cd55724',
      'files/ibm-plex-mono-latin-600-normal.woff2': 'cecb8f0bc58b996a828bc0a23e2814e4acec33f0f531adf565c0248e242061e1',
      'files/ibm-plex-mono-latin-ext-400-italic.woff': 'fea64fa2b07a8fcef2302331f3a104712855fddeff87918590381d028fb40b63',
      'files/ibm-plex-mono-latin-ext-400-italic.woff2': '867139253d41a9a0387223311e46b684c03571c1f6b79e23e2b4113a8a933614',
      'files/ibm-plex-mono-latin-ext-400-normal.woff': '9d068c31f5ddfabefa8835d1b2b432f11c3e06dbd9bf33b2fc5563cc394a1832',
      'files/ibm-plex-mono-latin-ext-400-normal.woff2': '7ba7a2b0f611cda114878d9412ed356481ee5232c7b188ac2fad4d01dd6c4263',
      'files/ibm-plex-mono-latin-ext-600-normal.woff': '1b843b14784d6bb972528e1e79cf58463f16751b8918f38232f8efc735570147',
      'files/ibm-plex-mono-latin-ext-600-normal.woff2': '9203938fd230cf46d99e63f962b78fcdbe42dddf0937b64c69cb2c693916dc10',
      'files/ibm-plex-mono-symbols2-400-italic.woff': '0806a0a550f7ee5af8e1e79f6d79d08dd762b0374298c8cdb26c2b6a65d2fce0',
      'files/ibm-plex-mono-symbols2-400-italic.woff2': 'b3bd8d82bb461cafa5d8b8842c24f1576faa70014dee691f8c5bccf42af6e568',
      'files/ibm-plex-mono-symbols2-400-normal.woff': 'f8a51cc338065a23018570c31db7f6eb765cb5873276c9a3b4d223be2d66b686',
      'files/ibm-plex-mono-symbols2-400-normal.woff2': 'afe2b708d2857614368aaa41aff592e2eac2395ca40efc101381741f141bc5be',
      'files/ibm-plex-mono-symbols2-600-normal.woff': '18477983803571758acdba4b813ff84e205ce61d29d4d762f53ec79b074a1283',
      'files/ibm-plex-mono-symbols2-600-normal.woff2': '5cd1570b419f46b36069f21c1bab17f4db08c25f174dcf3f0f15e9b82e4f2488',
      'files/ibm-plex-mono-vietnamese-400-italic.woff': 'cc8f87bff5ad6e2a33386310f9b7268cd8cdf201f89fc12930ed0a12b4ead4c3',
      'files/ibm-plex-mono-vietnamese-400-italic.woff2': 'b9eead9c273a0e6a1b275dcebfac853def30e538b7e203cb35b6bfa2c8203ace',
      'files/ibm-plex-mono-vietnamese-400-normal.woff': '96bbe8b83101a899d1e8c252f86f7198045a9fa0b077613c8cf6a570cf0e9a6b',
      'files/ibm-plex-mono-vietnamese-400-normal.woff2': 'aeaa5b49508dca08599d12f8782b5d24366418d8dfc57d391589458dbe8b0d77',
      'files/ibm-plex-mono-vietnamese-600-normal.woff': '7a8946f4d582183587f7374b2a3a013018d03736a08bbb64db90d21585e6b1d0',
      'files/ibm-plex-mono-vietnamese-600-normal.woff2': '858d2e209a29fc620bf146a897a76d48bb16ba77804da03029fc21ad0d385912',
    },
  },
  'node_modules/@fontsource-variable/jetbrains-mono': {
    label: 'JetBrains Mono', version: '5.3.0', integrity, pins,
  },
  'node_modules/@fontsource-variable/inter': {
    label: 'Inter', version: '5.3.2',
    integrity: 'sha512-uCZvVMkXSHx/ZIfx4ahVFFH1iyI+Lm2utPI5X12NXXfoAjWBm50tC6N9clm5vBrAl0Fm0sa5Vrnr1qYGcEs67A==',
    pins: {
      'files/inter-cyrillic-ext-wght-italic.woff2': 'dfa9381011695d66bacda34c27d4d06ff0cb6cd4d3ce96a01fd7fbca79066b38',
      'files/inter-cyrillic-ext-wght-normal.woff2': '3dbdfc81234bd786067d769931f1d0906c68d28680f642b5a3f2de7b46abb0fe',
      'files/inter-cyrillic-wght-italic.woff2': 'afd287395ebe76e4d05ca731e1bd128f64375ae30b1bcd2fb0b26c3b793aa80f',
      'files/inter-cyrillic-wght-normal.woff2': '1edcfd00add24ab7d3d5615c581ebcfcb05f18490679092d25ed39551dba086c',
      'files/inter-greek-ext-wght-italic.woff2': '76ad34b01e090a033bdaa2f7e246c2973930d8a58339ad2472d5ae303fe7d8bd',
      'files/inter-greek-ext-wght-normal.woff2': '9f4d457df581f97116a801ebbb317f42fd18c15362ac63622dcd783d757de798',
      'files/inter-greek-wght-italic.woff2': 'b4dfbc2badd45224c9097bdf905c16c26955adf794b9987be57ba1f3741e5de3',
      'files/inter-greek-wght-normal.woff2': '3200c2fa36ae1ea9bf3090889e9c3fb97cab4422df551400eb46c2dca3c93ae3',
      'files/inter-latin-ext-wght-italic.woff2': '7ebe1c7b50e945491741592799c5bc6095217f8f683e125a7bdd1eda6021d1eb',
      'files/inter-latin-ext-wght-normal.woff2': '8bfb02595f5ea5b0869793008207c2b3cd9f8bebb4760c53f761c23c5d80b110',
      'files/inter-latin-wght-italic.woff2': '94073473b0d3759d87f0e7553950f69e296c6def2164c83967e3bce5ea404ade',
      'files/inter-latin-wght-normal.woff2': '7607354f1c7c3affaa83d5efbc70b35528d5f4a9d2976f5537c21a5ffc9caa90',
      'files/inter-vietnamese-wght-italic.woff2': '315fe9c5d336067e676e3dea23b01c715f52e124943c306fd14b4a3ed3a3e97a',
      'files/inter-vietnamese-wght-normal.woff2': 'b3d4ae8f6a279afbc6693def1554dfdd725aa35e3fef0ded09e227c644a858be',
      'index.css': '85daf1376862aed7ef45155866b3f6fa42c17a9f4ab6d9d7c68c2f66e5c3b8e3',
      'wght-italic.css': 'a6e38d2c175c9169debd1a10da8ca993a3dfcaed181ac6a86dd41e75d6d4d1bc',
      'LICENSE': '3b0a5fca3d17942cde889069889dedbbbd075e9b599968c82a95f4d944e9b345',
    },
  },
};

export function approvedInput(owner, path) {
  return Object.hasOwn(fonts[owner].pins, path.slice(owner.length + 1));
}

export function approvedFont(root, path, entry) {
  const spec = fonts[path];
  const name = path.split('/').at(-1);
  return entry?.version === spec.version && entry.license === 'OFL-1.1' && entry.integrity === spec.integrity &&
    entry.resolved === `https://registry.npmjs.org/${path.slice('node_modules/'.length)}/-/${name}-${spec.version}.tgz` &&
    Object.entries(spec.pins).every(([file, sha]) => hash(readFileSync(join(root, path, file))) === sha);
}

// KaTeX 0.16.47 ships math fonts alongside its MIT-licensed renderer.
export const fontNotices = {
  ...fonts,
  'node_modules/katex': {
    label: 'KaTeX',
    pins: {
      'LICENSE': '766ccc1f306c885aa45542a9846bbd0a505b27a0374f146778171c2254ce18e3',
      'dist/fonts/KaTeX_AMS-Regular.ttf': '68534840bcfdd2bffb6f0e8deb48684dd01e7f04ea2813267577afb906de1d13',
      'dist/fonts/KaTeX_AMS-Regular.woff': '30da91e84c893f875e252689faebdc590b2871145e8adc7f9a9d4dbd8ce0b251',
      'dist/fonts/KaTeX_AMS-Regular.woff2': '0cdd387c9590a1a9f9794560022dbb59654a7d86f187aa0c81495ad42d3a7308',
      'dist/fonts/KaTeX_Caligraphic-Bold.ttf': '07d8e303ce4fc12b4bb54f1004170dd190a1f3db45d400fe68060df3e0897268',
      'dist/fonts/KaTeX_Caligraphic-Bold.woff': '1ae6bd7475590e97e7f145a89e09ccde322f7a6bc0b91607b1c8b8ee28290fed',
      'dist/fonts/KaTeX_Caligraphic-Bold.woff2': 'de7701e42cf1f4cf0b766c03fb27977207eee2f4fd5d76fa82188406da43ea4c',
      'dist/fonts/KaTeX_Caligraphic-Regular.ttf': 'ed0b74372feefcbb9c0666b2e210da37b7e49fa7fbbf3eeb11db5f693dacfbb7',
      'dist/fonts/KaTeX_Caligraphic-Regular.woff': '3398dd02302557a793f2863f88e02d96ce10df2abffa07c8e9fa90775116e65c',
      'dist/fonts/KaTeX_Caligraphic-Regular.woff2': '5d53e70ad607c2352162dec9e0923fb54ecdafaccbf604cd8dcf7d00facb989b',
      'dist/fonts/KaTeX_Fraktur-Bold.ttf': '9163df9c7122432e6495b4229fa9071cf9ae86a758ae5efc4924ec2e1a6dbce1',
      'dist/fonts/KaTeX_Fraktur-Bold.woff': '9be7ceb88004ab8ad124082246fbfcca4091e36385d4ec6ed1df67375dad50fb',
      'dist/fonts/KaTeX_Fraktur-Bold.woff2': '74444efd593c005e3f4573b44524704c0af0a937fe911cca9e94068d0d140d3f',
      'dist/fonts/KaTeX_Fraktur-Regular.ttf': '1e6f9579e90e2cac37f8f60a597c436e075c114385652b7cbeb0dec0421291b3',
      'dist/fonts/KaTeX_Fraktur-Regular.woff': '5e28753be717dac97f559f49bc10be9cf3c124ddcabda6659d11cb68febc6463',
      'dist/fonts/KaTeX_Fraktur-Regular.woff2': '51814d270d06ff0255dba0799994fa4d8c84d11f09951d47595f4abb1f3602dc',
      'dist/fonts/KaTeX_Main-Bold.ttf': '138ac28d1663b3037e9c5f52371fa5c63d8324f4a38d22cd573e6ea3a3fd0cf8',
      'dist/fonts/KaTeX_Main-Bold.woff': 'c76c5d696297d51b9cb1639c7da4334f0e7dec81b42b11213b5e25ef671bb822',
      'dist/fonts/KaTeX_Main-Bold.woff2': '0f60d1b897938ec918c8ce073092411baf9438f6739465693ff18b0f9d20b021',
      'dist/fonts/KaTeX_Main-BoldItalic.ttf': '70ee1f64a20f2048c21940ef46d0144fd215baa953ca69afd1e31e98544f708f',
      'dist/fonts/KaTeX_Main-BoldItalic.woff': 'a6f7ec0d846ac7ad975adb8959c37ed49b94acbc4ae436db9ce9e20287e4a64c',
      'dist/fonts/KaTeX_Main-BoldItalic.woff2': '99cd42a3c072d918f2f44984a807cf7aa16e13545fd0875fc07c6c65f99e715b',
      'dist/fonts/KaTeX_Main-Italic.ttf': '0d85ae7cc30f23790a7f1a58c4a112fdca8aae769b6ba11429af1d98b1b6cb3a',
      'dist/fonts/KaTeX_Main-Italic.woff': 'f1d6ef86f3b11a528bd5185199bd2443ecb2b0dead96d88674b5a2c12be24bdf',
      'dist/fonts/KaTeX_Main-Italic.woff2': '97479ca6cce906abc961ecac96faa5f9ca2e61b8e7670d475826bcdee9a7c267',
      'dist/fonts/KaTeX_Main-Regular.ttf': 'd0332f52868370fd83ae7fa46470f90c8f2eab2fcf12bc4f88080b340c95a830',
      'dist/fonts/KaTeX_Main-Regular.woff': 'c6368d87e8a1a3a5d337623d83d8dc4b868f242a9ad476237d6f8d1e0f168cdc',
      'dist/fonts/KaTeX_Main-Regular.woff2': 'c2342cd8b869e01752a9321dc17213fc40d4d04c79688c1d43f2cf316abd7866',
      'dist/fonts/KaTeX_Math-BoldItalic.ttf': 'f9377ab0271cda59af24bcffbd46a4d0c8a3572ffafdbb38de2ad5ea7b0d5ee5',
      'dist/fonts/KaTeX_Math-BoldItalic.woff': '850c0af5c2238497febaf5e461d880bf458c341f42f4f330f1b1ab5698b1998e',
      'dist/fonts/KaTeX_Math-BoldItalic.woff2': 'dc47344dbb6cb5b655c8460d561f4df5f501b90c804ad3c6cec65fe322351ab1',
      'dist/fonts/KaTeX_Math-Italic.ttf': '08ce98e51b04d58945a301e639e02b6998af29fdfd61a7b8afdd07bbfc479d4a',
      'dist/fonts/KaTeX_Math-Italic.woff': '8a8d244581371912b8f3f5a23e2437cb2a59cd9bcaebb0346e722c05737a2571',
      'dist/fonts/KaTeX_Math-Italic.woff2': '7af58c5ec8f132a2ddde9027c6d7814decce4d3b822a11192a42a20e2e973264',
      'dist/fonts/KaTeX_SansSerif-Bold.ttf': '1ece03f79f95277d57dc7f6b435a74e1379b0d46104a8530286b60ff49369ea0',
      'dist/fonts/KaTeX_SansSerif-Bold.woff': 'ece03cfd83e22c212cdef66feb8442d25a083beb988db3f1883f3f9738d750ba',
      'dist/fonts/KaTeX_SansSerif-Bold.woff2': 'e99ae51144bf1232efcc1bfe5add36262c6866b0faab24fa75740e1b98577a62',
      'dist/fonts/KaTeX_SansSerif-Italic.ttf': '3931dd81faed86ba021bb2bbdc36f5bed9a38d6b4f4077aca59b265aa1b02083',
      'dist/fonts/KaTeX_SansSerif-Italic.woff': '91ee67500cc0129aa0ace3ac5c61ff1692102f0f31d02b69347fba35dcb75bf2',
      'dist/fonts/KaTeX_SansSerif-Italic.woff2': '00b26ac825e2095056396e0553b8ac26d3f8ad158c3826e28b4c45b385c4714a',
      'dist/fonts/KaTeX_SansSerif-Regular.ttf': 'f36ea897e19f4a2e571d1e900e4e3710e438deb05a842486045ba0a3e616a4ad',
      'dist/fonts/KaTeX_SansSerif-Regular.woff': '11e4dc8a6471ff6d6ee561d53d10fde8f7489e798257ff449c5d37c197435605',
      'dist/fonts/KaTeX_SansSerif-Regular.woff2': '68e8c73ef42afd3ccec58bf0fba302cce448938e7fc020a5e31f8a952eee1342',
      'dist/fonts/KaTeX_Script-Regular.ttf': '1c67f068fea8bb09bf099c088b1cf64bd27516a6e07f4684344873564bb66a67',
      'dist/fonts/KaTeX_Script-Regular.woff': 'd96cdf2b3bdd4d64a8fd5f74a4c467f123a8a73931cd435889f08ffaf9bf947a',
      'dist/fonts/KaTeX_Script-Regular.woff2': '036d4e95149b69ff9bcc0cd55771efeb25ffa3947293e69acd78d5ac328c684b',
      'dist/fonts/KaTeX_Size1-Regular.ttf': '95b6d2f1a50173bfedb8c63e1d1c99b10427d0a4df4201cb44513b226951a22b',
      'dist/fonts/KaTeX_Size1-Regular.woff': 'c943cc986384f59e86bea5fd7dc50a9c4dfe567a7c05eb40d6790720dead97c9',
      'dist/fonts/KaTeX_Size1-Regular.woff2': '6b47c40166b6dbe21a5dfca7718413f2147fd2399be1ba605d8ad39cedf25dfe',
      'dist/fonts/KaTeX_Size2-Regular.ttf': 'a6b2099fb555c60e3a0db3a08842ebf1d732c6eb4e4bf44913613bed4fc4e39b',
      'dist/fonts/KaTeX_Size2-Regular.woff': '2014c523c3210bcc166648c4d4cc57f05b747df07a24277bf71c51e67dc79e3d',
      'dist/fonts/KaTeX_Size2-Regular.woff2': 'd04c54219f9eaec6d4d4fd42dfb28785975a4794d6b2fc71e566b9cd6db842dd',
      'dist/fonts/KaTeX_Size3-Regular.ttf': '500e04d54f0d51666332c9d2089aa803be22aa878eca539e59fa53c6e522b082',
      'dist/fonts/KaTeX_Size3-Regular.woff': '6ab6b62e9b62dae2c00dd90f791bd10950be0ecc3490d7d6045f51c2e8fe0949',
      'dist/fonts/KaTeX_Size3-Regular.woff2': '73d591271b1604960cb10bb90fee021670af7297017e0e98480b332d11f51995',
      'dist/fonts/KaTeX_Size4-Regular.ttf': 'c647367d1dd4e162468717d020e1fc0f1dc5c26ebfdffbe55261713bf88c5877',
      'dist/fonts/KaTeX_Size4-Regular.woff': '99f9c6750b489c9462bf04900bd3f939df9b829339daaaaa99ef5495cdddea58',
      'dist/fonts/KaTeX_Size4-Regular.woff2': 'a4af7d414440a1c1790825cfb700cf9cf43b0f2c4b04f0ebc523011ad9853ec0',
      'dist/fonts/KaTeX_Typewriter-Regular.ttf': 'f01f3e87d9c6a61c0c081ceb577abd864eb00a612f7ac1620dd6915fad2ef5aa',
      'dist/fonts/KaTeX_Typewriter-Regular.woff': 'e14fed02b1aba7ce9f5afd5844b5d0321b22351febc720e0de8b8723527609f7',
      'dist/fonts/KaTeX_Typewriter-Regular.woff2': '71d517d67827787cfabdf186914cc3358eda539e37931941f2b2fd4a21f68c0b',
    },
  },
};

export function checkFonts(out, names) {
  const app = join(import.meta.dirname, '..');
  for (const [file, sha] of Object.entries(fontNotices['node_modules/katex'].pins)) {
    if (hash(readFileSync(join(app, 'node_modules/katex', file))) !== sha) {
      throw new Error(`KaTeX: changed ${file}`);
    }
  }
  const issues = [];
  const expected = new Set(Object.values(fontNotices).flatMap(({ pins }) =>
    Object.entries(pins).filter(([file]) => /\.(woff2?|ttf)$/.test(file)).map(([, sha]) => sha)));
  const check = (name, bytes) => {
    const sha = hash(bytes);
    if (!expected.has(sha)) issues.push(`${name}: unapproved font bytes`);
  };
  for (const name of names) {
    const file = join(out, name);
    if (/\.(woff2?|ttf|otf)$/i.test(name)) check(name, readFileSync(file));
    if (!/\.(html|css)$/.test(name)) continue;
    const text = readFileSync(file, 'utf8');
    if (name.endsWith('.html')) {
      for (const [path, { label }] of Object.entries(fontNotices)) {
        const notice = readFileSync(join(import.meta.dirname, '..', path, 'LICENSE'), 'utf8');
        if (!text.includes(`<pre>${notice}</pre>`)) issues.push(`${name}: missing ${label} notice`);
      }
    }
    for (const match of text.matchAll(/data:font\/[^;]+;base64,([A-Za-z0-9+/=]+)/g)) check(name, Buffer.from(match[1], 'base64'));
  }
  return issues;
}
