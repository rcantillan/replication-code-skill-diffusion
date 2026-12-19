"""CSV and endpoint-matrix helpers for the slope index of inequality."""
import csv
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[2]
DOMAINS = ('Cognitive', 'Physical')
def read_csv(path):
    with path.open(newline='') as stream:
        return list(csv.DictReader(stream))


def write_csv(path, rows):
    if not rows:
        raise ValueError(f'No rows for {path}')
    with path.open('w', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def entity_means(values, entity_index, domain_index, n_entities, denominators):
    flat = 2*entity_index+domain_index
    return np.stack([np.bincount(flat, weights=values[:, s], minlength=2*n_entities)
                     .reshape(n_entities, 2)/denominators for s in range(values.shape[1])], axis=2)


def load_system(all_rows, system):
    rows = [r for r in all_rows if r['system'] == system and r['panel'] == 'A']
    if not rows:
        raise ValueError(f'No panel-A endpoints: {system}')
    keys = [(r['entity'], r['requirement']) for r in rows]
    if len(set(keys)) != len(keys):
        raise ValueError('Duplicate entity/requirement endpoint cells')
    entities = sorted({r['entity'] for r in rows})
    requirements = sorted({r['requirement'] for r in rows})
    emap, rmap = {e: i for i, e in enumerate(entities)}, {r: i for i, r in enumerate(requirements)}
    ei = np.array([emap[r['entity']] for r in rows])
    ri = np.array([rmap[r['requirement']] for r in rows])
    di = np.array([DOMAINS.index(r['domain']) for r in rows])
    initial = np.array([int(r['present_start']) for r in rows])
    final = np.array([int(r['present_end']) for r in rows])
    if not np.isin(initial, (0, 1)).all() or not np.isin(final, (0, 1)).all():
        raise ValueError('Nonbinary observed states')
    values = np.array([[initial[i], final[i], 0, float(r['state_full']),
                        float(r['state_symmetric']), float(r['state_distance'])]
                       for i, r in enumerate(rows)])
    if not np.isfinite(values).all() or np.any((values < 0) | (values > 1)):
        raise ValueError('Invalid saved state probabilities')
    denominators = np.bincount(2*ei+di, minlength=2*len(entities)).reshape(len(entities), 2)
    if np.any(denominators == 0):
        raise ValueError('Each retained entity must have both domains')
    meta = {}
    requirement_domains = {}
    for row in rows:
        item = (int(row['quintile']), int(row['status_year']))
        if row['entity'] in meta and meta[row['entity']] != item:
            raise ValueError('Inconsistent entity status metadata')
        meta[row['entity']] = item
        if row['requirement'] in requirement_domains and requirement_domains[row['requirement']] != row['domain']:
            raise ValueError('Conflicting requirement domain')
        requirement_domains[row['requirement']] = row['domain']
    return rows, entities, requirements, ei, ri, di, initial, final, values, denominators, meta, requirement_domains


