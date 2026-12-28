#!/bin/sh
# Prepare a confined JVM for Vis' sandbox proxy, then run the real command.
#
# Written by vis-lang-clojure. Edits are lost: the extension rewrites this file
# whenever its content differs from the release it ships.
set -u

home=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)

# The Clojure CLI uses JAVA_CMD for classpath resolution and for the main JVM.
# The npm shadow-cljs launcher calls java on PATH instead.
if [ -n "${VIS_SESSION_TMPDIR:-}" ]; then
  wrapper=$home/bin/java
  real_java=${VIS_LANG_CLOJURE_REAL_JAVA:-}
  if [ -z "$real_java" ] || [ "$real_java" -ef "$wrapper" ]; then
    real_java=$(command -v "${JAVA_CMD:-java}")
  fi
  if [ -z "$real_java" ] || [ "$real_java" -ef "$wrapper" ]; then
    real_java=$(
      IFS=:
      set -f
      for directory in $PATH; do
        candidate=${directory:-.}/java
        if [ -x "$candidate" ] && [ ! "$candidate" -ef "$wrapper" ]; then
          printf '%s\n' "$candidate"
          break
        fi
      done
    )
  fi
  if [ -z "$real_java" ]; then
    echo "vis-lang-clojure: could not find the Java executable" >&2
    exit 127
  fi
  VIS_LANG_CLOJURE_REAL_JAVA=$real_java
  JAVA_CMD=$wrapper
  case ":$PATH:" in
    *":$home/bin:"*) ;;
    *) PATH=$home/bin:$PATH ;;
  esac
  export VIS_LANG_CLOJURE_REAL_JAVA JAVA_CMD PATH
fi
url=${https_proxy:-${HTTPS_PROXY:-${http_proxy:-${HTTP_PROXY:-}}}}

if [ -z "$url" ]; then
  exec "$@"
fi

rest=${url#*://}
credential=
authority=$rest
case $rest in
  *@*)
    credential=${rest%@*}
    authority=${rest##*@}
    ;;
esac
authority=${authority%%/*}
host=${authority%%:*}
port=${authority##*:}
if [ "$port" = "$authority" ]; then
  port=
fi
user=${credential%%:*}
password=
case $credential in
  *:*) password=${credential#*:} ;;
esac

options="-Duser.home=$home"
if [ -n "$host" ] && [ -n "$port" ]; then
  options="$options -Dhttp.proxyHost=$host -Dhttp.proxyPort=$port"
  options="$options -Dhttps.proxyHost=$host -Dhttps.proxyPort=$port"
  options="$options -Dhttp.nonProxyHosts=localhost|127.0.0.1"
fi

java=java
if [ -n "${JAVA_CMD:-}" ]; then
  java=$JAVA_CMD
elif [ -n "${JAVA_HOME:-}" ] && [ -x "$JAVA_HOME/bin/java" ]; then
  java=$JAVA_HOME/bin/java
fi

bundle=${SSL_CERT_FILE:-${CURL_CA_BUNDLE:-${NODE_EXTRA_CA_CERTS:-}}}
if [ -n "$bundle" ] && [ -r "$bundle" ]; then
  key=$(cksum < "$bundle" | tr ' ' '-')
  store=$home/trust-$key.p12
  if [ ! -f "$store" ]; then
    # An install and a JVM can start at the same time: publish the whole file at once.
    "$java" "$home/VisTrust.java" "$bundle" "$store.$$" >/dev/null 2>&1 &&
      mv -f "$store.$$" "$store" || rm -f "$store.$$"
  fi
  if [ -f "$store" ]; then
    options="$options -Djavax.net.ssl.trustStore=$store"
    options="$options -Djavax.net.ssl.trustStoreType=PKCS12"
    options="$options -Djavax.net.ssl.trustStorePassword=changeit"
  fi
fi

mkdir -p "$home/.m2"

# Downloaded artifacts are shared with the person's own tools: the extension
# grants that directory to this run and names it here, and the JVM reaches it
# through the Maven home this preamble owns.
repository=${VIS_LANG_CLOJURE_MAVEN_REPO:-}
if [ -n "$repository" ]; then
  mkdir -p "$repository"
  if [ ! -e "$home/.m2/repository" ]; then
    ln -s "$repository" "$home/.m2/repository" 2>/dev/null || true
  fi
fi
umask 077
{
  echo '<settings>'
  if [ -n "$repository" ]; then
    echo "  <localRepository>$repository</localRepository>"
  fi
  echo '  <proxies>'
  echo '    <proxy>'
  echo '      <id>vis-sandbox</id>'
  echo '      <active>true</active>'
  echo '      <protocol>http</protocol>'
  echo "      <host>$host</host>"
  echo "      <port>$port</port>"
  if [ -n "$user" ]; then
    echo "      <username>$user</username>"
    echo "      <password>$password</password>"
  fi
  echo '      <nonProxyHosts>localhost|127.0.0.1</nonProxyHosts>'
  echo '    </proxy>'
  echo '  </proxies>'
  echo '</settings>'
} > "$home/.m2/settings.xml.$$"
mv -f "$home/.m2/settings.xml.$$" "$home/.m2/settings.xml"

JAVA_TOOL_OPTIONS="$options${JAVA_TOOL_OPTIONS:+ $JAVA_TOOL_OPTIONS}"
export JAVA_TOOL_OPTIONS
exec "$@"
