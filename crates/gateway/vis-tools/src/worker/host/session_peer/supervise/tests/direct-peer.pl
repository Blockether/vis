use strict;
use warnings;
use JSON::PP;
use POSIX ();

my ($outside) = @ARGV;
binmode STDIN;
binmode STDOUT;
$| = 1;
sub reply { print encode_json({id => $_[0], value => $_[1]}), "\n" or die $!; }
sub exact {
    my ($length) = @_;
    my $bytes = '';
    while (length $bytes < $length) {
        read(STDIN, $bytes, $length - length($bytes), length($bytes)) or die 'short frame';
    }
    return $bytes;
}
sub chunk { print pack('CQ>N', 0, $_[0], length($_[1])), $_[1] or die $!; }
my $state;
while (my $line = <STDIN>) {
    my $frame = decode_json($line);
    my ($id, $op) = @{$frame}{qw(id op)};
    if ($op eq 'hello') {
        reply($id, { protocol_version => 2, role => 'session', limits => $frame->{limits},
                    features => [], codec => {id => 'fake', version => 1} });
    } elsif ($op eq 'configure') {
        reply($id, {});
    } elsif ($op eq 'restore') {
        $state = '';
        while (1) {
            my ($marker, $stream, $size) = unpack('CQ>N', exact(13));
            die 'bad stream' if $marker != 0 || $stream != $id;
            last unless $size;
            $state .= exact($size);
        }
        die 'bad restore' unless $state eq 'checkpoint';
        reply($id, {});
    } elsif ($op eq 'capture') {
        chunk($id, $state);
        chunk($id, '');
        reply($id, { omissions => [] });
    } elsif ($op eq 'eval') {
        if (open(my $denied, '>', "$outside/blocked")) { close($denied); die 'outside was writable'; }
        my $child = fork();
        die $! unless defined $child;
        if (!$child) {
            close(STDIN);
            close(STDOUT);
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
