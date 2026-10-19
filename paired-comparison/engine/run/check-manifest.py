#!/usr/bin/env python3
"""Read-only finite schedule, payload, and shard validation; no simulation."""
import argparse
import hashlib
import json
import re
import sys
from pathlib import Path

SCHEMA = 'paperA-v4-runner-manifest-1'
EXTENSION_SCHEMA = 'paperA-v4-runner-manifest-2'
DOMAINS = ['SAMPLE', 'BB', 'NPB']
METHODS = ['V4-BB-ET-T8-v1', 'V4-BB-CAL-G025-T8-v1', 'V4-NPB-ET-T8-v1',
           'V4-NPB-BCA-BOOT-v1', 'V4-MOKKEN-WALD-v1', 'V4-MOKKEN-RP-v1',
           'V4-DIAG-SCREENED-IF-WALD-v1', 'V4-DIAG-SCREENED-BB-BCA-v1']


def sha(path):
    with path.open('rb') as source:
        digest = hashlib.sha256()
        for chunk in iter(lambda: source.read(1048576), b''):
            digest.update(chunk)
        return digest.hexdigest()


def array(value):
    return value if isinstance(value, list) else [value]


def key(*values):
    return json.dumps(list(values), ensure_ascii=False, separators=(',', ':'))


def identifier(value):
    return isinstance(value, str) and bool(re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9_.-]*', value))


def integer(value):
    return isinstance(value, int) and not isinstance(value, bool) and 1 <= value <= 2147483647


def check(manifest_path, payload_root=None, output_dirs=(), require_complete=False):
    manifest_hash = sha(manifest_path)
    assert Path(str(manifest_path) + '.sha256').read_text().strip() == manifest_hash, 'manifest SHA-256 mismatch'
    m = json.loads(manifest_path.read_text())
    assert m['schema_version'] in [SCHEMA, EXTENSION_SCHEMA], 'unknown schema'
    extended = m['schema_version'] == EXTENSION_SCHEMA
    assert m['allocator'] == 'SORTED_FULL_FINITE_DOMAIN_KEY_CONTIGUOUS_V1', 'unknown seed allocator'
    assert array(m['rng_kind']) == ["L'Ecuyer-CMRG", 'Inversion', 'Rejection'], 'RNG contract mismatch'
    if not extended:
        assert array(m['seed_domains']) == DOMAINS, 'seed domains mismatch'
    else:
        assert m['sample_factory_seed_contract'] == 'EXPLICIT_SAMPLE_SEED_IN_JOB_CONTEXT_V1', 'factory seed contract mismatch'
        assert m['endpoint_key_contract'] == 'JOB_METHOD_B_INNER_ID_V2', 'endpoint inner contract mismatch'
    assert m['mode'] in ['GCP', 'FIXTURE'] and m['phase'] in ['pilot', 'production', 'empirical', 'fixture'], 'invalid mode/phase'
    assert m['mode'] != 'FIXTURE' or m['phase'] == 'fixture', 'fixture is not a scientific run'
    assert identifier(m['namespace']) and identifier(m['protocol_revision']), 'invalid namespace/revision'
    assert integer(m['seed_start']), 'invalid seed start'
    b = array(m['B_grid'])
    assert b and all(integer(x) for x in b) and b == sorted(set(b)), 'invalid B prefix grid'
    methods = array(m['method_ids'])
    assert methods and len(methods) == len(set(methods)) and set(methods) <= set(METHODS), 'invalid methods'
    jobs = m['jobs']
    assert jobs, 'empty schedule'
    job_ids, pairs = set(), set()
    expected = []
    for j in jobs:
        assert identifier(j['condition_id']) and integer(j['replicate_id']), 'invalid job key'
        pair = (j['condition_id'], j['replicate_id'])
        assert pair not in pairs, 'duplicate condition/replicate'
        pairs.add(pair)
        job_id = 'r-' + hashlib.sha256(key(j['condition_id'], str(j['replicate_id'])).encode()).hexdigest()
        assert j['job_id'] == job_id and job_id not in job_ids, 'job ID mismatch/duplicate'
        job_ids.add(job_id)
        inner = j.get('inner_replicates', 1)
        reused = bool(j.get('source_id'))
        assert integer(inner) and inner <= 3, 'invalid inner count'
        assert extended or (inner == 1 and not reused), 'extension requires schema2'
        if inner > 1:
            assert set(methods) <= set(METHODS[:4]), 'repeated inner draws require four primary resampling methods'
        if reused:
            assert inner == 1, 'stored source supports one inner vector'
            domains = ['NPB']
        else:
            domains = DOMAINS + (['BB2', 'NPB2'] if inner >= 2 else []) + (['BB3', 'NPB3'] if inner >= 3 else [])
        expected.extend({'job_id': job_id, 'domain': d, 'seed_key': key(m['namespace'], j['condition_id'], str(j['replicate_id']), d)} for d in domains)
    assert [j['job_id'] for j in jobs] == sorted(job_ids), 'noncanonical full schedule'
    expected.sort(key=lambda row: row['seed_key'])
    if extended:
        assert array(m['seed_domains']) == list(dict.fromkeys(s['domain'] for s in expected)), 'extension domain map mismatch'
    assert m['seed_start'] + len(expected) - 1 <= 2147483647, 'seed range overflow'
    for i, row in enumerate(expected):
        row['seed'] = m['seed_start'] + i
    assert m['seeds'] == expected, 'seed map collision/range/allocator mismatch'
    for r in m.get('excluded_ranges', []):
        assert integer(r['lower']) and integer(r['upper']) and r['lower'] <= r['upper'], 'invalid excluded range'
        assert not any(r['lower'] <= s['seed'] <= r['upper'] for s in expected), 'historical seed-range overlap'
    inputs = m['input_files']
    paths = set()
    assert inputs, 'empty payload manifest'
    for row in inputs:
        p = Path(row['path'])
        assert not p.is_absolute() and '..' not in p.parts and row['path'] not in paths, 'unsafe/duplicate payload path'
        assert re.fullmatch(r'[0-9a-f]{64}', row['sha256']), 'invalid payload SHA-256'
        paths.add(row['path'])
        if payload_root:
            assert sha(payload_root / p) == row['sha256'], f'payload checksum mismatch: {p}'
    if extended:
        sources = m.get('reuse_sources', [])
        sources = list(sources.values()) if isinstance(sources, dict) else sources
        for j in jobs:
            if not j.get('source_id'):
                continue
            matches = [source for source in sources if source['source_id'] == j['source_id']]
            assert len(matches) == 1, 'stored source ID absent/duplicated'
            source = matches[0]
            for name in ['response_matrix', 'bb_draws']:
                value = source[name]
                matches = [row for row in inputs if row['path'] == value['path'] and row['sha256'] == value['sha256']]
                assert len(matches) == 1, 'stored source checksum is not in input manifest'
            assert integer(source['expected_n']) and source['expected_n'] >= 2, 'invalid stored n'
            assert integer(source['expected_J']) and source['expected_J'] >= 2, 'invalid stored J'
            assert integer(source['total_draws']) and source['total_draws'] >= max(b), 'stored BB count too small'
            assert integer(source['original_scalar_seed']) and source['original_seed_key'] and source['source_run_id'], 'incomplete historical provenance'
            assert len(array(source['original_rng_kind'])) == 3, 'stored source RNG provenance incomplete'
    seen, failures = set(), []
    for output in output_dirs:
        assert (output / 'manifest-binding' / 'sha256').read_text().strip() == manifest_hash, 'output directory manifest mismatch'
        for cp in sorted(output.glob('shard-*-checkpoint.json')):
            checkpoint = json.loads(cp.read_text())
            assert checkpoint['manifest_hash'] == manifest_hash, 'checkpoint manifest mismatch'
            scheduled = array(checkpoint['job_ids'])
            assert len(scheduled) == len(set(scheduled)) and set(scheduled) <= job_ids, 'invalid shard assignment'
            completed = array(checkpoint['completed'])
            failed = array(checkpoint['failed'])
            assert len(completed) == len(set(completed)) and len(failed) == len(set(failed)), 'duplicate checkpoint progress'
            assert not set(completed) & set(failed) and set(completed + failed) <= set(scheduled), 'invalid checkpoint progress'
        for commit_path in sorted((output / 'commits').glob('*.json')):
            commit = json.loads(commit_path.read_text())
            j = commit['job_id']
            assert j in job_ids and j not in seen, 'unscheduled/duplicate committed job'
            assert commit_path.name == j + '.json', 'commit filename mismatch'
            assert commit['manifest_hash'] == manifest_hash, 'commit manifest mismatch'
            assert integer(commit['attempt']), 'invalid attempt'
            assert commit['payload_file'] == f"{j}-attempt-{commit['attempt']}.rds", 'unsafe payload filename'
            assert sha(output / 'jobs' / commit['payload_file']) == commit['payload_sha256'], 'result checksum mismatch'
            assert commit['execution_status'] in ['SUCCESS', 'EXECUTION_ERROR'], 'invalid execution status'
            seen.add(j)
            if commit['execution_status'] != 'SUCCESS':
                failures.append(j)
    missing = sorted(job_ids - seen)
    assert not require_complete or not missing, 'missing scheduled jobs'
    return dict(status='PASS', manifest_hash=manifest_hash, scheduled_jobs=len(jobs),
                domain_keys=len(expected), committed_jobs=len(seen),
                execution_error_job_ids=failures, missing_job_ids=missing,
                inspection='MANIFEST_AND_BYTE_CHECKSUMS_ONLY_RDS_SCHEMA_REQUIRES_R_MERGER')


def main():
    if not __debug__:
        print('Validation must run without Python optimization (-O).', file=sys.stderr)
        return 1
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('manifest', type=Path)
    parser.add_argument('--payload-root', type=Path)
    parser.add_argument('--output-dir', type=Path, action='append', default=[])
    parser.add_argument('--require-complete', action='store_true')
    args = parser.parse_args()
    try:
        result = check(args.manifest, args.payload_root, args.output_dir, args.require_complete)
    except (AssertionError, OSError, KeyError, TypeError, ValueError) as error:
        print(json.dumps(dict(status='FAIL', error_message=str(error))), file=sys.stderr)
        return 1
    print(json.dumps(result, indent=2))
    return 0


if __name__ == '__main__':
    sys.exit(main())
