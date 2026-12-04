(ns com.blockether.vis.test-builtins
  "Lazytest hook of the `:test` alias that registers the built-in extensions."
  (:require [lazytest.hooks :as hooks]))

(hooks/defhook
  builtins
  "Install the guest page handlers and register the built-in extensions as at
   startup. Only the page and maintenance slots are filled: `wiring/install!` also starts the
   journal tailer, which tests start only when they need it. A test
   that triggers the first registration inside a temporary registry loses it for
   the whole process, because the manifest registers each entry only once."
  (pre-test-run [_config m]
                ((requiring-resolve 'com.blockether.vis.internal.python.host/install-page-handlers!)
                 (requiring-resolve 'com.blockether.vis.internal.runtime.guest/python-page-result)
                 (requiring-resolve 'com.blockether.vis.internal.runtime.guest/python-page-call))
                ((requiring-resolve 'com.blockether.vis.compat.compiled-extensions/install-maintenance!))
                ((requiring-resolve 'com.blockether.vis.internal.extension.manifest/initialize!))
                (if-let [root (System/getenv "VIS_TEST_SESSION_PACKAGE")]
                  (let [register-package! (requiring-resolve 'com.blockether.vis.internal.runtime.packages/register!)
                        make-adapter (requiring-resolve 'com.blockether.vis.internal.runtime.process/make-adapter)]
                    ((requiring-resolve 'com.blockether.vis.internal.session.runtime/register!)
                     (make-adapter (register-package! root))))
                  ((requiring-resolve 'com.blockether.vis.internal.session.runtime/register!)
                   @(requiring-resolve 'com.blockether.vis.internal.runtime.python/adapter)))
                m))
