/* Words that a reading prefers over others that sound the same: "zrób commit" and not "zrób co mit". A list becomes a
 * letter tree. The search in gigaam.inc walks it along each reading, and each letter of a listed word adds a bonus. */
#include "internal.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

#define ENDING 3 /* letters that a language may add to a listed word: "commit", "commitami" */

/* Words that developers say inside sentences of other languages, in their basic form: an ending may follow, as in
 * "commitami". Common words belong here, not the names of one project: those did not help.
 *
 * Leave out a word that another language uses in plain text, such as "script", "response" or "client": it replaces the
 * ordinary word there. Keep words that the model already writes well. Without them a listed word that sounds similar can
 * take their place. A word that another language writes with an accent, such as "caché", needs its accented form in
 * ORDINARY. Measure each new word on sentences with it and on sentences with the words it sounds like. */
#define SOFTWARE \
    "commit\npush\npull request\nmerge\nrebase\nbranch\nworktree\ncherry-pick\nsquash\nstash\ndiff\nfork\n" \
    "repo\nGitHub\nGitLab\nissue\nreview\ncode review\ndeploy\ndeployment\nbuild\nrelease\nrelease notes\n" \
    "changelog\nstaging\npipeline\nworkflow\nDocker\nKubernetes\ncluster\ngateway\nfrontend\nbackend\n" \
    "endpoint\nAPI\nJSON\nWebSocket\nwebhook\nrequest\nquery\ntimeout\nretry\ncache\ntoken\nprompt\nagent\n" \
    "subagent\nsession\nruntime\nframework\npackage\ncrate\ncargo\nclippy\nlinter\nrefactor\nrefactoring\n" \
    "debug\ndebugger\nbug\nbugfix\nhotfix\nfeature\nfeature flag\nsnapshot\nbenchmark\nREADME\nplugin\nhook\n" \
    "callback\nasync\nthread\nmutex\nstream\nsocket\nbuffer\ndaemon\nproxy\nschema\nSQLite\nPostgres\nRedis\n" \
    "TypeScript\nJavaScript\nPython\nRust\nReact\nNode\nBash\nClojure\nLinux\nmacOS\nAndroid\niPhone\n" \
    "Claude\nCodex\nGemini\nOpenAI\nAnthropic\nChatGPT\nVis\nCompanion\nsandbox\nscheduler\nlayout\nsidebar\n" \
    "dropdown\ntooltip\npopup\ndark mode\nscreenshot\nmock\nfixture\nunit test\ncoverage\nregex\nparser\n" \
    "compiler\ndecoder\nencoder\nmemory leak\nstack trace\nwarning\ndefault\nenum\nstruct\nupstream\nupload\n" \
    "download\nupdate\nupgrade\ndependency\ndependencies\nmonorepo\nworkspace\ntoolchain\ndashboard\n" \
    "backlog\nticket\nfeedback\ndowntime\nwrapper\npayload\noverflow\nfallback\npolling\nrate limit\n" \
    "root cause\nprefix\nappend\nartifact\nhelper\nworker\nfooter\nheader\nscroll\nflush\nloop\npadding\n" \
    "reconnect\nrender\npatch\nqueue\nlockfile\nstring\nlinker\nlookup\npath\nbatch\nfetch\nhash\nlock\n"
/* English says these as two words too: "check out this page", "roll back the change". */
#define NOT_IN_ENGLISH "checkout\nrollback\n"
/* Ordinary words that would lose to a listed one, such as "build", "repo", "patch" or "footer". The same bonus keeps them
 * apart. A beginning is enough: "futera" also stands for "futerał". */
#define ORDINARY \
    "błąd\nbłędy\nbłędu\nbłędów\nraport\nrusz\nstruktura\nstrukturę\nstruktury\nstrukturze\npatrz\n" \
    "paczk\nprefiks\nkomm mit\nfutera\najent\ncaché\nrépon\nréact\nschéma\npréfix\ndéploy\ndéploi\ndécod\ncratèr\n" \
    "artefact\nsocquet\ncargó\ntoquen\n"
/* The same for English. In other languages "built" is a wrong spelling of "build". */
#define ORDINARY_ENGLISH "bill\nbuilt\ncash\nnote\nthird\nthreat\n"
/* The same for the others: Italian. English says "demon" and "daemon" alike, and developers mean the second one. */
#define ORDINARY_OTHERS "demone\n"

/* English knows these words, and there they compete with ordinary ones that sound like them: "bill" must not become
 * "build". A smaller bonus repairs as many. Measured on 2026-12-28 with synthetic speech. */
tstt_words *tstt_software_words(int english, const char *const *vocab, int V) {
    tstt_words *w = english ? tstt_words_new(SOFTWARE ORDINARY ORDINARY_ENGLISH, 1.f, 6, vocab, V)
                            : tstt_words_new(SOFTWARE NOT_IN_ENGLISH ORDINARY ORDINARY_OTHERS, 1.5f, 6, vocab, V);
    if (w) w->sure = -.35f; /* below it is speech in strong noise, where listed words would be guesses */
    return w;
}

struct tstt_letter { int child, next; unsigned char letter, end; };

static int follow(const tstt_letter *tree, int node, unsigned char letter) {
    int c = tree[node].child;
    while (c && tree[c].letter != letter) c = tree[c].next;
    return c;
}
static unsigned char lower(unsigned char c) { return c >= 'A' && c <= 'Z' ? (unsigned char)(c + 32) : c; }

tstt_words *tstt_words_new(const char *list, float bonus, int beam, const char *const *vocab, int V) {
    if (!list || !(bonus >= 0.f && bonus <= 8.f) || beam < 1 || beam > TSTT_BEAM_MAX) return NULL;
    const size_t len = strlen(list), tokens = (size_t)V;
    if (len > TSTT_WORDS_MAX) return NULL;
    /* Each byte adds one node at most. */
    tstt_words *w = (tstt_words *)calloc(1, sizeof *w + (len + 1) * sizeof *w->tree + tokens * (sizeof *w->first + 1));
    if (!w) return NULL;
    w->tree = (tstt_letter *)(w + 1);
    w->first = (tstt_first *)(w->tree + len + 1);
    w->starts = (unsigned char *)(w->first + tokens);
    w->bonus = bonus;
    w->sure = -INFINITY;
    w->beam = beam;
    int count = 1, node = 0;
    for (const unsigned char *p = (const unsigned char *)list; *p; p++) {
        if (*p == '\n') { node = 0; continue; }
        const unsigned char letter = lower(*p);
        int c = follow(w->tree, node, letter);
        if (!c) {
            c = count++;
            w->tree[c] = (tstt_letter){0, w->tree[node].child, letter, 0};
            w->tree[node].child = c;
        }
        node = c;
        w->tree[node].end |= p[1] == '\n' || !p[1];
    }
    for (int spaced = 1; spaced >= 0; spaced--) {
        for (int i = 0; i < V; i++) {
            if ((strncmp(vocab[i], "\xe2\x96\x81", 3) == 0) != spaced) continue;
            tstt_match at = {0};
            const float gain = tstt_words_step(w, &at, vocab[i]);
            if (gain <= 0.f || at.node <= 0) continue;
            w->starts[i] = spaced ? TSTT_START_SPACED | TSTT_START : TSTT_START;
            w->first[w->n_first++] = (tstt_first){i, gain};
        }
        if (spaced) w->n_spaced = w->n_first;
    }
    return w;
}
void tstt_words_free(tstt_words *w) { free(w); }

float tstt_words_step(const tstt_words *w, tstt_match *at, const char *piece) {
    float gain = 0.f;
    for (const unsigned char *p = (const unsigned char *)piece; *p; p++) {
        unsigned char c = lower(*p);
        if (p[0] == 0xE2 && p[1] == 0x96 && p[2] == 0x81) { p += 2; c = ' '; }
        const int letter = c >= 0x80 || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9');
        const int starts = (c & 0xC0) != 0x80; /* later bytes of a letter count with its first one */
        int node = at->node >= 0 ? follow(w->tree, at->node, c) : 0;
        if (!node) {
            gain -= at->part;
            at->part = 0.f;
            /* A phrase can fail at the start of a word that is listed itself. */
            if (at->node > 0 && !at->inside) node = follow(w->tree, 0, c);
        }
        /* The word before is safe once it ends. A longer listed word, as "deployment", keeps the bonus of "deploy". */
        if (!letter) {
            if (at->tail > ENDING + 1) gain -= at->word;
            at->tail = 0, at->word = 0.f;
        } else if (at->tail && starts && ++at->tail > ENDING + 1 && !node) {
            gain -= at->word;
            at->tail = 0, at->word = 0.f;
        }
        at->inside = letter;
        at->node = node ? node : letter ? -1 : 0;
        if (!node) continue;
        if (starts) at->part += w->bonus, gain += w->bonus;
        if (w->tree[node].end) at->word += at->part, at->part = 0.f, at->tail = 1;
    }
    return gain;
}
