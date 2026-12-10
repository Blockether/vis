use strict;
use warnings;
use IO::Socket::UNIX;
use JSON::PP;
use POSIX ();

my ($path, $outside) = @ARGV;
sub connect_peer { IO::Socket::UNIX->new(Peer => $path, Type => SOCK_STREAM) or die $!; }
my $control = connect_peer();
sub reply { print {$control} encode_json({id => $_[0], value => $_[1]}), "\n" or die $!; }
my $state;
while (my $line = <$control>) {
    my $frame = decode_json($line);
    my ($id, $op) = @{$frame}{qw(id op)};
    if ($op eq 'hello') {
        reply($id, { protocol_version => 2, role => 'session', limits => $frame->{limits},
                    features => [], codec => {id => 'fake', version => 1} });
    } elsif ($op eq 'configure') {
        reply($id, {});
    } elsif ($op eq 'restore') {
        my $bulk = connect_peer();
        print {$bulk} $frame->{source}->{token}, "\n" or die $!;
        { local $/; $state = <$bulk>; }
        close($bulk);
        die 'bad restore' unless $state eq 'checkpoint';
        reply($id, {});
    } elsif ($op eq 'capture') {
        my $bulk = connect_peer();
        print {$bulk} $frame->{sink}->{token}, "\n", $state or die $!;
        close($bulk);
        reply($id, { omissions => [] });
    } elsif ($op eq 'eval') {
        if (open(my $denied, '>', "$outside/blocked")) { close($denied); die 'outside was writable'; }
        my $child = fork();
        die $! unless defined $child;
        if (!$child) {
            close($control);
            POSIX::setsid() or die $!;
            for (1..200) {
                open(my $beat, '>>', 'heartbeat') or die $!;
                print {$beat} '.' or die $!;
                close($beat);
                select(undef, undef, undef, .03);
            }
            exit 0;
        }
        sleep 6;
    } else { die "unexpected $op"; }
}
