#!/usr/bin/env python3
"""Independent standard-library audit of a completed six-partition DAT export.

Usage: python VERIFICA_INDIPENDENTE.py --run runs/PAPER6_...
No ReSCIA code or saved R objects are used to reconstruct domains or edits.
"""
import argparse
import csv
import hashlib
import json
import re
from collections import Counter
from pathlib import Path


def read_csv(path):
    with path.open(encoding="utf-8-sig", newline="") as handle:
        return list(csv.DictReader(handle))


def canonical(value):
    value = value.strip()
    return str(int(value)) if value.isdigit() else value


def read_domains(path):
    result = {}
    for line in path.read_text().splitlines():
        if not line.strip() or line.lstrip().startswith("*"):
            continue
        name, position, width = line[:6].strip(), int(line[6:10]), int(line[10])
        values = set()
        tail = line[11:]
        for offset in range(0, len(tail), 8):
            lo, hi = tail[offset:offset + 4].strip(), tail[offset + 4:offset + 8].strip()
            if not lo and not hi:
                continue
            if lo == hi == "B":
                values.add("")
            else:
                values.update(str(v) for v in range(int(lo), int(hi) + 1))
        if name in result:
            assert result[name][0:2] == (position, width)
            result[name][2].update(values)
        else:
            result[name] = (position, width, values)
    return result


def read_lists(directory):
    and_names = {line[:6].strip() for line in (directory / "LISTE.dat").read_text().splitlines()
                 if line.strip() and not line.lstrip().startswith("*")}
    lists = {}
    for line in (directory / "STRUTT.dat").read_text().splitlines():
        if not line.strip() or line.lstrip().startswith("*"):
            continue
        chunks = [line[i:i + 6].strip() for i in range(0, len(line), 6)]
        lists.setdefault(chunks[0], []).extend(v for v in chunks[1:] if v)
    return lists, and_names


def condition_values(body, domain):
    if not body.strip():
        return {""}
    values = set()
    for item in body.split(","):
        item = item.strip()
        if item == "B":
            values.add("")
        elif "-" in item:
            lo, hi = item.split("-")
            values.update(str(v) for v in range(int(lo), int(hi) + 1))
        else:
            values.add(canonical(item))
    assert values <= domain, "Rule value outside its original domain"
    return values


def read_rules(directory, domains):
    lists, and_names = read_lists(directory)
    logical_lines, pending = [], ""
    for line in (directory / "REGOLE.dat").read_text().splitlines():
        line = line.strip()
        if not line or line.startswith(("*", "#")):
            continue
        continued = line.endswith("%")
        pending += " " + (line[:-1] if continued else line)
        if not continued:
            logical_lines.append(pending.strip())
            pending = ""
    assert not pending
    pattern = re.compile(r"([A-Za-z][A-Za-z0-9_.]*)\s*([(<])([^)]*)\)")
    rules = []
    for line in logical_lines:
        assert not pattern.sub("", line).strip(), f"Unparsed SCIA rule: {line}"
        expanded = [{}]
        for match in pattern.finditer(line):
            name, kind, body = match.groups()
            members = [name] if name in domains else lists[name]
            terms = {}
            for variable in members:
                values = condition_values(body, domains[variable][2])
                terms[variable] = domains[variable][2] - values if kind == "<" else values
            if name in lists and name not in and_names:
                expanded = [dict(old, **{variable: values}) for old in expanded
                            for variable, values in terms.items()]
            else:
                assert all(not set(old).intersection(terms) for old in expanded)
                expanded = [dict(old, **terms) for old in expanded]
        rules.extend(expanded)
    return rules, len(logical_lines)


def read_records(path, domains):
    raw = path.read_text().splitlines()
    needed = max(position + width - 1 for position, width, _ in domains.values())
    assert all(len(line) >= needed for line in raw), "Short fixed-width record"
    columns = {name: [canonical(line[position - 1:position - 1 + width]) for line in raw]
               for name, (position, width, _) in domains.items()}
    return raw, columns


def validate(columns, domains, rules):
    size = len(next(iter(columns.values())))
    masks = {}
    invalid_domain = 0
    for variable, values in columns.items():
        masks[variable] = {}
        for row, value in enumerate(values):
            bit = 1 << row
            masks[variable][value] = masks[variable].get(value, 0) | bit
            if value not in domains[variable][2]:
                invalid_domain |= bit
    failed_records = invalid_domain
    failure_count = 0
    rule_counts = []
    for rule in rules:
        failed = (1 << size) - 1
        for variable, accepted in rule.items():
            mask = 0
            for value in accepted:
                mask |= masks[variable].get(value, 0)
            failed &= mask
            if not failed:
                break
        count = failed.bit_count()
        rule_counts.append(count)
        failure_count += count
        failed_records |= failed
    return {"invalid_mask": failed_records, "invalid_records": failed_records.bit_count(),
            "out_of_domain_records": invalid_domain.bit_count(),
            "record_edit_violations": failure_count, "rule_counts": rule_counts}


def encode_csv(records, mapping):
    columns = {r['SCIA']: [] for r in mapping}
    for row in records:
        value = {k: canonical(v) for k,v in row.items()}
        age = value['D1']
        value['VAUX_AGE'] = '1' if age.isdigit() and 15 <= int(age) <= 120 else (
            '2' if age.isdigit() and 0 <= int(age) <= 14 else '')
        value['VAUX_D3B'] = ('1' if value['D3A_OTHER'] == '1' else
                            '2' if value['D3A_OTHER'] == '0' else '') if value['D3A_REF'] == '0' else ''
        binaries = [value[f'D3B_{i}'] for i in list(range(1,15))+list(range(31,43))+[46]]
        value['VAUX_NAT'] = '1' if value['D3A_HOME'] == '1' else (
            '2' if '1' in binaries else '3' if all(x == '0' for x in binaries) else '') if value['D3A_HOME'] == '0' else ''
        # HOME=1 takes precedence independently of the OTHER/HOME branch above.
        if value['D3A_HOME'] == '1': value['VAUX_NAT'] = '1'
        for field in mapping:
            x = value[field['original']]
            if field['encoding'] == 'nonblank_to_1': x = '1' if x else ''
            columns[field['SCIA']].append(x)
    return columns


def audit(root, run):
    directory = root / 'input_SCIA'
    register = read_csv(root / 'INPUT_HASHES.csv')
    for row in register:
        p = root / row['file']
        assert p.stat().st_size == int(row['bytes'])
        assert hashlib.md5(p.read_bytes()).hexdigest() == row['md5'], row['file']
    common = read_csv(root / 'data/input_manifest.csv')
    for row in common:
        assert hashlib.md5((root / row['path']).read_bytes()).hexdigest() == row['md5']
    domains = read_domains(directory / 'VARDOM.dat')
    rules, source_rules = read_rules(directory, domains)
    assert len(domains) == 75 and source_rules == len(rules) == 657
    before_raw, before_cols = read_records(directory / 'DATI.dat', domains)
    before = validate(before_cols, domains, rules)
    assert len(before_raw) == 30000 and before['invalid_records'] == 10500
    mapping = read_csv(directory / 'MAPPA_VARIABILI.csv')
    responses = [r['SCIA'] for r in mapping if r['role'] == 'response']
    auxiliary = [r['SCIA'] for r in mapping if r['role'] == 'derived_VAUX']
    assert len(responses) == 71 and len(auxiliary) == 3
    original = read_csv(root / 'data/FL525_30000.csv')
    reference = read_csv(root / 'data/FL525_30000_riferimento_SSPICE.csv')
    assert encode_csv(original, mapping) == before_cols
    ref_check = validate(encode_csv(reference, mapping), domains, rules)
    assert ref_check['invalid_records'] == 0
    ids = [str(int(s[:8])) for s in before_raw]
    assert ids == [r['ID_RECORD'] for r in original] == [r['ID_RECORD'] for r in reference]
    names = [r['original'] for r in mapping if r['role'] == 'response']
    damaged = [sum(a[v] != b[v] for v in names) for a,b in zip(original, reference)]
    assert sum(damaged) == 44176 and sum(x > 0 for x in damaged) == 10500
    assert all((n > 0) == bool(before['invalid_mask'] & (1 << i)) for i,n in enumerate(damaged))
    outputs = {
        'ReSCIA': (run / 'DATI_CORRETTI_RESCIA.dat', run / 'FL525_RESCIA_RICOSTRUITO.csv', 41409, 9480),
        'SCIA': (root / 'baseline_SCIA/DATI_FINALI_SCIA.dat', root / 'baseline_SCIA/FL525_SCIA_RICOSTRUITO.csv', 41891, 9333),
    }
    result = {'verification_status':'PASS', 'run':run.name, 'records':30000,
        'source_edits':657, 'modeled_variables':75, 'response_variables':71,
        'valid_before':19500, 'invalid_before':10500,
        'reference_invalid':ref_check['invalid_records'], 'altered_response_cells':sum(damaged),
        'input_record_edit_violations':before['record_edit_violations'],
        'input_out_of_domain_records':before['out_of_domain_records'],
        'input_and_metadata_hashes_verified':True, 'methods':{}}
    vectors = {}; datasets = {}
    for method, (dat, csv_path, expected, aux_expected) in outputs.items():
        after_raw, after_cols = read_records(dat, domains)
        after = validate(after_cols, domains, rules)
        assert after['invalid_records'] == after['out_of_domain_records'] == 0
        assert len(after_raw) == 30000 and [r[:8] for r in after_raw] == [r[:8] for r in before_raw]
        decoded_csv = read_csv(csv_path)
        assert [r['ID_RECORD'] for r in decoded_csv] == ids
        assert encode_csv(decoded_csv, mapping) == after_cols
        response_counts = []; aux_counts = []; unchanged_valid = 0
        for i in range(30000):
            changed = [v for v in domains if before_cols[v][i] != after_cols[v][i]]
            response_counts.append(sum(v in responses for v in changed))
            aux_counts.append(sum(v in auxiliary for v in changed))
            assert 'V00075' not in changed
            if not (before['invalid_mask'] & (1 << i)):
                assert not changed
                assert original[i] == decoded_csv[i]
                unchanged_valid += 1
            assert sum(original[i][v] != decoded_csv[i][v] for v in names) == response_counts[i]
        assert sum(response_counts) == expected and sum(aux_counts) == aux_expected
        assert unchanged_valid == 19500
        vectors[method] = response_counts; datasets[method] = decoded_csv
        result['methods'][method] = dict(valid_after=30000, invalid_after=0,
            record_edit_violations_after=after['record_edit_violations'],
            modified_response_cells=sum(response_counts), modified_auxiliary_cells=sum(aux_counts),
            initially_valid_records_changed=0, identifiers_and_END_preserved=True,
            exported_raw_responses_and_recomputed_auxiliaries_verified=True)
    reported = read_csv(run / 'CONFRONTO_RESCIA_SCIA_RECORD.csv')
    diagnostics = read_csv(run / 'DIAGNOSTICA_RECORD_RESCIA.csv')
    for i, row in enumerate(reported):
        assert row['ID_RECORD'] == ids[i]
        assert int(row['ReSCIA_celle']) == vectors['ReSCIA'][i]
        assert int(row['SCIA_celle']) == vectors['SCIA'][i]
        assert int(diagnostics[i]['celle_risposte_modificate']) == vectors['ReSCIA'][i]
    invalid_rows = [i for i in range(30000) if before['invalid_mask'] & (1 << i)]
    paired = Counter('ReSCIA_lower' if vectors['ReSCIA'][i] < vectors['SCIA'][i] else
                     'SCIA_lower' if vectors['ReSCIA'][i] > vectors['SCIA'][i] else 'equal'
                     for i in invalid_rows)
    result['paired_response_costs'] = dict(paired)
    result['identical_corrected_response_vectors'] = sum(
        all(datasets['ReSCIA'][i][v] == datasets['SCIA'][i][v] for v in names) for i in invalid_rows)
    spec = read_csv(root / 'PARTIZIONI_PAPER.csv')
    owner = {x['SCIA']:int(x['partition'][1:]) for x in spec if x['role'] == 'owned'}
    assignments = [max(owner.get(v, 0) for v in rule) for rule in rules]
    assert [assignments.count(k) for k in range(1,7)] == [29,266,93,142,115,12]
    result['original_input_invalid_by_block'] = {}
    for k in range(1,7):
        label=f'P{k:02d}'
        bag=[x['SCIA'] for x in spec if x['partition']==label]
        result['original_input_invalid_by_block'][label]=validate(
            {v:before_cols[v] for v in bag}, {v:domains[v] for v in bag},
            [r for r,a in zip(rules,assignments) if a == k])['invalid_records']
    stages = read_csv(run / 'PARTITION_REPORT.csv')
    assert all(x['full_closure_complete']=='TRUE' and x['unresolved']=='0' for x in stages)
    result['all_six_derivations_complete'] = True
    result['max_donations'] = max(float(x['donations'])
        for p in (run / 'partitions').glob('P*/DONOR_USAGE.csv') for x in read_csv(p))
    candidates=[]
    for i in invalid_rows:
        a = datasets['ReSCIA'][i]; b = datasets['SCIA'][i]
        if original[i]['D3C']=='1' and a['D3C']==b['D3C']=='0' and a['Q3']==b['Q3']=='':
            candidates.append(dict(ID_RECORD=ids[i], ReSCIA=vectors['ReSCIA'][i],SCIA=vectors['SCIA'][i]))
    result['routing_examples'] = candidates[:20]
    for ident in ['24028','4045']:
        i=ids.index(ident)
        result.setdefault('old_example_records',{})[ident] = {
            'before_D3C':original[i]['D3C'],
            'ReSCIA_D3C':datasets['ReSCIA'][i]['D3C'], 'SCIA_D3C':datasets['SCIA'][i]['D3C'],
            'ReSCIA_Q3':datasets['ReSCIA'][i]['Q3'],'SCIA_Q3':datasets['SCIA'][i]['Q3'],
            'ReSCIA_cost':vectors['ReSCIA'][i], 'SCIA_cost':vectors['SCIA'][i]}
    (run / 'INDEPENDENT_VALIDATION.json').write_text(json.dumps(result, indent=2)+'\n')
    return result


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', required=True)
    parser.add_argument('--run', required=True)
    args = parser.parse_args()
    print(json.dumps(audit(Path(args.root).resolve(), Path(args.run).resolve()), indent=2))


