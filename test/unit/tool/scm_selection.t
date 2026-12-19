#!/usr/bin/perl

use strict;
use warnings;
use FindBin qw($Bin);
use lib "$Bin/../..";
use includes;
use Test::More;
use File::Temp qw(tempdir);
use tool::scm;
use Statistics::Distributions;

{
    package SCMTestOutput;
    sub new { my ($class, %args) = @_; return bless \%args, $class; }
    sub have_output { return $_[0]->{available}; }
    sub get_single_value { my ($self, %args) = @_; return $self->{$args{attribute}}; }
    sub minimization_successful { return [[ $_[0]->{minimization_successful} ]]; }
}

{
    package SCMTestModel;
    sub new { my ($class, %args) = @_; return bless \%args, $class; }
    sub outputs { return $_[0]->{outputs}; }
    sub nthetas { return $_[0]->{nthetas}; }
    sub full_name { return 'mock.mod'; }
}

{
    package SCMTestSearch;
    our $AUTOLOAD;
    sub AUTOLOAD {
        my $self = shift;
        my ($name) = $AUTOLOAD =~ /::([^:]+)$/;
        return if $name eq 'DESTROY';
        $self->{$name} = shift if @_;
        return $self->{$name};
    }
    sub run_xv_pred_step { $_[0]->{xv_calls}++; }
    sub write_final_models { $_[0]->{final_written}++; }
    sub run { return main::analyze_search($_[0]); }
}

my $dir = tempdir(CLEANUP => 1);
my $case = 0;
sub search {
    my (%args) = @_;
    my $direction = $args{direction} || 'forward';
    my @models;
    my @relations;
    for my $candidate (@{$args{candidates}}) {
        my $output = SCMTestOutput->new(
            available => exists $candidate->{available} ? $candidate->{available} : 1,
            ofv => $candidate->{ofv},
            minimization_successful => $candidate->{status});
        push @models, SCMTestModel->new(
            outputs => $candidate->{no_outputs} ? undef : [$output],
            nthetas => $candidate->{nthetas} // ($direction eq 'forward' ? 11 : 9));
        push @relations, { parameter => 'CL', covariate => $candidate->{name}, state => 1 };
    }
    my $base = SCMTestModel->new(outputs => [], nthetas => 10);
    my $log = "$dir/case" . ++$case . ".log";
    return bless {
        direction => $direction, candidates => \@models, step_relations => \@relations,
        prepared_models => [{own => \@models}], models => [$base],
        base_criteria_values => {ofv => exists $args{base} ? $args{base} : -100},
        included_relations => {}, p_value => defined $args{p} ? $args{p} : 0.001,
        only_successful => exists $args{only} ? $args{only} : 1,
        xv_pred_data => $args{xv}, logfile => [$log], directory => "$dir/",
        gof => $args{gof} || 'p_value',
    }, 'SCMTestSearch';
}

sub select_candidates {
    my ($search) = @_;
    my $method = $search->{gof} eq 'p_value' ? \&tool::scm::gof_pval : \&tool::scm::gof_ofv;
    return $method->($search, $search->{direction}, $search->{models}[0], 1, [{1 => 10.828, 2 => 13.816}]);
}

sub selection {
    my ($search) = @_;
    my (@result, $error, @warnings);
    {
        local $SIG{__WARN__} = sub { push @warnings, @_ };
        eval { @result = select_candidates($search); 1 } or $error = $@;
    }
    return (\@result, $error, \@warnings);
}

sub log_contents {
    my ($search) = @_;
    open my $fh, '<', $search->{logfile}[0] or die $!;
    local $/;
    return <$fh>;
}

sub analyze_search {
    my ($search) = @_;
    $search->{search_direction} = $search->{direction};
    $search->{results} = [{own => [], subtools => [[]]}];
    $search->{relations} = {CL => {}};
    $search->{test_relations} = {CL => []};
    $search->{valid_states} = {continuous => [1, 2], categorical => [1, 2]};
    for my $relation (@{$search->{step_relations}}) {
        my $covariate = $relation->{covariate};
        $search->{relations}{CL}{$covariate}{ofv_changes} = {1 => 10.828, 2 => 13.816};
        push @{$search->{test_relations}{CL}}, $covariate;
        if ($search->{direction} eq 'backward') {
            $search->{included_relations}{CL}{$covariate} = {state => 2, nthetas => 1};
        }
    }
    if ($search->{direction} eq 'backward') {
        $_->{nthetas} = 10 + @{$search->{candidates}} - 1 for @{$search->{candidates}};
    }
    return tool::scm::modelfit_analyze($search, model_number => 1);
}

my ($result, $error, $warnings);
my $s = search(candidates => [
    {name => 'A', ofv => -110, status => 1},
    {name => 'B', ofv => -120, status => 1},
    {name => 'FAIL', ofv => -140, status => 0},
]);
($result, $error, $warnings) = selection($s);
is($error, undef, 'forward selection continues after a failed candidate');
is($result->[2], 'B', 'forward selects the successful candidate with smallest p-value');
ok(!exists $result->[4]{2}, 'failed forward candidate is not eligible');
is_deeply($warnings, [], 'forward failed fit generates no numeric warning');

for my $criterion (qw(p_value ofv crc)) {
    $s = search(gof => $criterion, only => 0, candidates => [
        {name => 'UNSUCCESSFUL', ofv => -120, status => 0},
        {name => 'SUCCESSFUL', ofv => -110, status => 1},
    ]);
    ($result, $error, $warnings) = selection($s);
    is($error, undef, "$criterion forward accepts finite unsuccessful fits when only_successful=0");
    is($result->[2], 'UNSUCCESSFUL', "$criterion forward ranks eligible unsuccessful fits normally");
    is_deeply($warnings, [], "$criterion forward generates no warning for finite unsuccessful fits");
}

$s = search(xv => 'mock', candidates => [
    {name => 'FAIL', ofv => -120, status => 0},
    {name => 'VALID', ofv => -101, status => 1},
]);
($result, $error, $warnings) = selection($s);
is($result->[2], 'VALID', 'XV does not select a failed forward candidate');
ok(!exists $result->[4]{0}, 'XV does not mark a failed candidate eligible');
is($s->{xv_calls}, 1, 'XV runs only for the valid selected model');
is_deeply($warnings, [], 'XV failed fit generates no warning');

for my $criterion (qw(p_value ofv crc)) {
    $s = search(direction => 'backward', gof => $criterion, candidates => [
        {name => 'A', ofv => -98, status => 1},
        {name => 'B', ofv => -99.5, status => 1},
        {name => 'C', ofv => -80, status => 1},
    ]);
    ($result, $error, $warnings) = selection($s);
    is($error, undef, "$criterion accepts valid backward inputs");
    is($result->[2], 'B', "$criterion selects the best successful removal");
    ok(!exists $result->[4]{2}, "$criterion retains a valid model above the removal threshold");
    is_deeply($warnings, [], "$criterion backward selection generates no warning");
}

for my $criterion (qw(p_value ofv crc)) {
    for my $p (0.001, 0) {
        $s = search(direction => 'backward', gof => $criterion, p => $p, xv => 'mock', candidates => [
            {name => 'VALID', ofv => -99, status => 1},
            {name => 'FAIL', ofv => -99.9, status => 0},
        ]);
        ($result, $error, $warnings) = selection($s);
        like($error, qr/Incomplete backward search.*CL-FAIL-1: unsuccessful minimisation/,
            "$criterion p=$p stops on mixed successful and failed removals");
        like(log_contents($s), qr/CL-FAIL-1: unsuccessful minimisation/,
            "$criterion p=$p records the failed relation and reason");
        is_deeply($warnings, [], "$criterion p=$p does not compare FAILED numerically");
        is($s->{xv_calls}, undef, "$criterion p=$p does not run XV for an incomplete step");
    }
}

$s = search(direction => 'backward', candidates => [
    {name => 'ONE', ofv => -99, status => 0},
    {name => 'TWO', ofv => -98, status => 0},
]);
($result, $error) = selection($s);
like($error, qr/CL-ONE-1: unsuccessful minimisation.*CL-TWO-1: unsuccessful minimisation/,
    'all failed backward candidates are named in the incomplete error');
like(log_contents($s), qr/FAILED.*999/s, 'failed p-value remains a display sentinel');

for my $only (0, 1) {
    for my $value (undef, '', 'not-a-number', 'NaN', 'Inf', '-Inf', '1e9999') {
        $s = search(only => $only, candidates => [
            {name => 'BAD', ofv => $value, status => 1},
            {name => 'GOOD', ofv => -120, status => 1},
        ]);
        ($result, $error, $warnings) = selection($s);
        is($result->[2], 'GOOD', 'invalid candidate OFV is excluded in forward selection');
        is_deeply($warnings, [], 'invalid forward OFV generates no numeric warning');

        $s = search(only => $only, direction => 'backward', candidates => [
            {name => 'BAD', ofv => $value, status => 1},
        ]);
        ($result, $error, $warnings) = selection($s);
        like($error, qr/CL-BAD-1: missing, non-numeric or non-finite OFV/,
            'invalid backward candidate OFV stops selection');
        is_deeply($warnings, [], 'invalid backward OFV generates no numeric warning');
    }
}

for my $criterion (qw(p_value ofv)) {
    for my $value ('not-a-number', 'NaN', 'Inf', '-Inf', '1e9999') {
        $s = search(gof => $criterion, base => $value,
            candidates => [{name => 'A', ofv => -120, status => 1}]);
        ($result, $error, $warnings) = selection($s);
        like($error, qr/SCM base OFV is missing, non-numeric or non-finite/,
            "$criterion rejects an invalid base OFV");
        is_deeply($warnings, [], "$criterion invalid base generates no numeric warning");
    }
    $s = search(gof => $criterion, direction => 'backward', base => undef,
        candidates => [{name => 'A', ofv => -99, status => 1}]);
    ($result, $error) = selection($s);
    like($error, qr/Backward search needs a 'base' OFV/, "$criterion rejects a missing backward base");
}

for my $only (0, 1) {
    for my $candidate (
        {name => 'NO_OUTPUT', no_outputs => 1},
        {name => 'NO_FILE', available => 0},
        {name => 'NO_STATUS', ofv => -99, status => undef},
    ) {
        $s = search(only => $only, direction => 'backward', candidates => [$candidate]);
        ($result, $error, $warnings) = selection($s);
        like($error, qr/Incomplete backward search.*CL-$candidate->{name}-1/,
            'missing output or minimisation status stops backward selection');
        is_deeply($warnings, [], 'missing output or status generates no warning');
    }
}

for my $criterion (qw(p_value ofv)) {
    $s = search(only => 0, direction => 'backward', gof => $criterion,
        candidates => [{name => 'FAILED_BUT_FINITE', ofv => -99, status => 0}]);
    ($result, $error) = selection($s);
    is($error, undef, "$criterion permits finite unsuccessful fits when only_successful=0");
    is($result->[2], 'FAILED_BUT_FINITE', "$criterion retains the only_successful=0 selection behavior");

    $s = search(direction => 'backward', gof => $criterion,
        candidates => [{name => 'KEEP', ofv => -80, status => 1}]);
    ($result, $error) = selection($s);
    is($error, undef, "$criterion no-removal case completes with valid inputs");
    is($result->[0], undef, "$criterion retains all relations when none qualify");
}

$s = search(candidates => [
    {name => 'A', ofv => -120, status => 1},
    {name => 'B', ofv => -125, status => 1},
]);
$s->{candidates}[0]{nthetas} = 10;
$s->{candidates}[1]{nthetas} = 10;
($result, $error) = selection($s);
is($result->[2], 'B', 'equal p-values preserve the greater OFV-drop tie break');

$s = search(direction => 'backward', p => 0, candidates => [
    {name => 'VALID', ofv => -99, status => 1},
]);
($result, $error) = selection($s);
is($result->[2], 'VALID', 'backward p=0 retains its valid-candidate behavior');

$s = search(direction => 'backward', gof => 'ofv', candidates => [
    {name => 'EQUAL', ofv => -89.172, status => 1},
]);
($result, $error) = selection($s);
is($result->[0], undef, 'OFV removal exactly at the threshold is not selected');

my @historical = (
    {name => 'AGE', ofv => -9716.39653, status => 0},
    {name => 'BWT', ofv => -9719.58081, status => 1},
    {name => 'CYP3A4SM', ofv => -9725.67588, status => 1},
    {name => 'FED3', ofv => -9631.51660, status => 0, nthetas => 8},
    {name => 'V2BWT', ofv => -9644.44391, status => 1},
    {name => 'T2DM', ofv => -9738.18818, status => 1, nthetas => 8},
);
$s = search(direction => 'backward', base => -9752.85964, candidates => \@historical);
($result, $error, $warnings) = selection($s);
like($error, qr/CL-AGE-1: unsuccessful minimisation.*CL-FED3-1: unsuccessful minimisation/,
    'historical first backward step stops on the two failed fits');
my $log = log_contents($s);
like($log, qr/CLAGE-1.*FAILED.*999/, 'historical failed AGE displays the failure sentinel');
unlike($log, qr/CLAGE-1[^\n]*YES!/, 'historical failed AGE is not marked eligible');
unlike($log, qr/CLT2DM-1[^\n]*YES!/, 'historical successful T2DM removal remains ineligible');
is_deeply($warnings, [], 'historical failed fits generate no numeric warning');

my @historical_bwd2 = (
    {name => 'AGE', ofv => -9713.83619, status => 1},
    {name => 'BWT', ofv => -9719.58094, status => 1},
    {name => 'CYP3A4SM', ofv => -9727.96014, status => 0},
    {name => 'FED3', ofv => -9633.96614, status => 0, nthetas => 8},
    {name => 'V2BWT', ofv => -9648.14467, status => 0},
    {name => 'T2DM', ofv => -9738.07452, status => 1, nthetas => 8},
);
$s = search(direction => 'backward', base => -9752.85965, candidates => \@historical_bwd2);
($result, $error) = selection($s);
like($error, qr/CL-CYP3A4SM-1: unsuccessful minimisation.*CL-FED3-1: unsuccessful minimisation.*CL-V2BWT-1: unsuccessful minimisation/,
    'historical backward-only run is incomplete when successful fits are required');
$s = search(direction => 'backward', base => -9752.85965, only => 0, candidates => \@historical_bwd2);
($result, $error) = selection($s);
is($error, undef, 'historical backward-only fits remain evaluable with only_successful=0');
is($result->[0], undef, 'historical backward-only numeric decisions produce no removal when only_successful=0');

for my $criterion (qw(p_value ofv crc)) {
    $s = search(direction => 'backward', gof => $criterion, candidates => [
        {name => 'VALID', ofv => -99, status => 1},
        {name => 'MISSING', no_outputs => 1},
    ]);
    my @captured_warnings;
    {
        local $SIG{__WARN__} = sub { push @captured_warnings, @_ };
        eval { analyze_search($s); 1 } or $error = $@;
    }
    like($error, qr/Incomplete backward search.*CL-MISSING-1: missing output/,
        "$criterion analysis propagates the incomplete backward error");
    is($s->{resulting_model}, undef, "$criterion analysis does not promote a candidate");
    is($s->{final_written}, undef, "$criterion analysis does not write a final model");
    is($s->{results}[0]{own}[0]{values}[0][0][1], undef,
        "$criterion analysis records missing OFV drop as undefined, not zero");
    is_deeply(\@captured_warnings, [], "$criterion incomplete analysis generates no warnings");
}

$s = search(direction => 'backward', candidates => [
    {name => 'MISSING_STATUS', ofv => -99, status => undef},
]);
$s->{base_criteria_values}{ofv} = 'NaN';
{
    local $SIG{__WARN__} = sub { die @_ };
    eval { analyze_search($s); 1 } or $error = $@;
}
like($error, qr/SCM base OFV is missing, non-numeric or non-finite/,
    'analysis rejects an invalid base before forming OFV drops');
is($s->{final_written}, undef, 'invalid base does not write a final model');

my $child = search(direction => 'backward', candidates => [
    {name => 'FAILED', ofv => -99, status => 0},
]);
my $parent = search(direction => 'backward', candidates => [
    {name => 'ONE', ofv => -99, status => 1},
    {name => 'TWO', ofv => -98, status => 1},
]);
$parent->{parent_threads} = 1;
$parent->{step_number} = 1;
$parent->{short_logfile} = ["$dir/recursive-short.log"];
$parent->{raw_results_file} = ["$dir/recursive-results.csv"];
{
    no warnings 'redefine';
    local *tool::scm::new = sub { return $child };
    local *common_options::restore_options = sub { return {} };
    eval { analyze_search($parent); 1 } or $error = $@;
}
like($error, qr/Incomplete backward search.*CL-FAILED-1/,
    'incomplete recursive backward step propagates to its parent');
is($parent->{final_written}, undef, 'recursive failure prevents a final parent model');

$child = search(direction => 'backward', candidates => [
    {name => 'FAILED', ofv => -99, status => 0},
]);
$parent = search(direction => 'forward', candidates => []);
$parent->{search_direction} = 'forward';
$parent->{both_directions} = 1;
$parent->{step_number} = 1;
$parent->{results} = [{own => []}];
$parent->{short_logfile} = ["$dir/both-short.log"];
$parent->{raw_results_file} = ["$dir/both-results.csv"];
{
    no warnings 'redefine';
    local *tool::scm::new = sub { return $child };
    local *common_options::restore_options = sub { return {} };
    eval { tool::scm::modelfit_post_fork_analyze($parent); 1 } or $error = $@;
}
like($error, qr/Incomplete backward search.*CL-FAILED-1/,
    'incomplete backward step propagates through a combined search');
is($parent->{final_written}, undef, 'combined search does not write a final backward model');

{
    my $inf = 9**9**9;
    my $nan = $inf - $inf;
    my @finite = (0, 1, -1, 3.14, -9752.85964, 1e300, '0', '42', '-9716.39653', '1e-5', '+7', ' 12');
    my @not_finite = (undef, '', ' ', 'abc', '12abc', 'FAILED', [1], {},
        $inf, -$inf, $nan, '1e9999', '-1e9999',
        'nan', 'NaN', 'NAN', '-nan', 'inf', 'Inf', '-Inf', '+inf', 'infinity', 'Infinity', '-infinity');
    my @warnings;
    local $SIG{__WARN__} = sub { push @warnings, @_ };
    ok(tool::scm::_finite_number($_), "_finite_number accepts '$_'") for @finite;
    ok(!tool::scm::_finite_number($_),
        '_finite_number rejects ' . (defined $_ ? "'$_'" : 'undef')) for @not_finite;
    is_deeply(\@warnings, [], '_finite_number generates no warnings');
}

done_testing();
