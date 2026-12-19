#!/usr/bin/env python3
"""Compare manually labelled sentence pairs; input is JSON on stdin."""
import json
import sys
from fractions import Fraction

LAYERS = ('en', 'ja', 'mixed')
THRESHOLDS = (50, 60, 70, 80, 90, 99)
NEGATIVE = ('number_unit', 'identifier', 'negation', 'scope_exception')
POSITIVE = ('word_order', 'spelling')


def metrics(rows, method, threshold, extracted_only=False):
    rows = [r for r in rows if not extracted_only or r['extracted']]
    tp = sum(r['label'] and r['extracted'] and r['scores'][method] >= threshold for r in rows)
    fp = sum(not r['label'] and r['extracted'] and r['scores'][method] >= threshold for r in rows)
    positives = sum(r['label'] for r in rows)
    negatives = len(rows) - positives
    return {'tp': tp, 'fp': fp, 'positives': positives, 'negatives': negatives,
            'precision': [tp, tp + fp], 'recall': [tp, positives], 'fpr': [fp, negatives]}


def validate(data):
    problems = []
    all_docs, all_origins = [], []
    for split in ('tuning', 'evaluation'):
        rows = data.get(split, [])
        if not rows:
            problems.append({'split': split, 'reason': 'no pairs or raters provided'})
        if not isinstance(rows, list):
            raise ValueError(split + ' must be a list')
        ids, pairs, docs, origins = set(), set(), set(), set()
        for r in rows:
            if not isinstance(r, dict):
                raise ValueError('pair must be an object')
            r.pop('label', None)
            pair_id = r['id']
            if not isinstance(pair_id, str) or not pair_id or pair_id in ids:
                raise ValueError('pair IDs must be unique nonempty strings')
            ids.add(pair_id)
            spans = r['spans']
            if not isinstance(spans, list) or len(spans) != 2:
                raise ValueError('two original spans required')
            for span in spans:
                if (not isinstance(span, dict) or not isinstance(span.get('document'), str)
                        or not span['document'] or not isinstance(span.get('origin'), str)
                        or not span['origin'] or type(span.get('start')) is not int
                        or type(span.get('end')) is not int or span['start'] < 0
                        or span['end'] <= span['start']):
                    raise ValueError('invalid original span')
                docs.add(span['document'])
                origins.add(span['origin'])
            pair = tuple(sorted((s['document'], s['start'], s['end']) for s in spans))
            if pair[0] == pair[1] or pair in pairs:
                raise ValueError('pair spans must differ and pairs must be unique')
            pairs.add(pair)
            if r['layer'] not in LAYERS or type(r['extracted']) is not bool:
                raise ValueError('invalid layer or extraction status')
            ratings = r['ratings']
            if not isinstance(ratings, list) or len(ratings) != 2:
                raise ValueError('two ratings required')
            for rating in ratings:
                if (not isinstance(rating, dict) or not isinstance(rating.get('rater'), str)
                        or not rating['rater'] or type(rating.get('label')) is not bool
                        or not isinstance(rating.get('reason'), str) or not rating['reason'].strip()):
                    raise ValueError('rating requires rater, boolean label and reason')
            if ratings[0]['rater'] == ratings[1]['rater']:
                raise ValueError('raters must be distinct')
            if ratings[0]['label'] != ratings[1]['label']:
                problems.append({'split': split, 'id': pair_id, 'reason': 'disagreement', 'ratings': ratings})
                continue
            r['label'] = ratings[0]['label']
            if not isinstance(r['categories'], list) or any(not isinstance(c, str) for c in r['categories']):
                raise ValueError('invalid categories')
            scores = r['scores']
            if not isinstance(scores, dict) or any(type(scores.get(m)) not in (int, float) or not 0 <= scores[m] <= 100 for m in ('current', 'difference')):
                raise ValueError('scores must be numbers between 0 and 100')
        all_docs.append(docs)
        all_origins.append(origins)
    if all_docs[0] & all_docs[1] or all_origins[0] & all_origins[1]:
        problems.append({'reason': 'tuning/evaluation document or origin overlap'})
    return problems


def evaluate(data):
    problems = validate(data)
    counts = {}
    for split in ('tuning', 'evaluation'):
        counts[split] = {}
        for layer in LAYERS:
            rows = [r for r in data.get(split, []) if r['layer'] == layer and 'label' in r]
            pos = sum(r['label'] for r in rows)
            neg = len(rows) - pos
            categories = {c: sum(r['label'] == expected and c in r['categories'] for r in rows)
                          for expected, names in ((False, NEGATIVE), (True, POSITIVE)) for c in names}
            counts[split][layer] = {'positive': pos, 'negative': neg, 'categories': categories}
            if pos < 30 or neg < 60 or any(n < 5 for n in categories.values()):
                problems.append({'split': split, 'layer': layer, 'reason': 'insufficient sample',
                                 'positive_missing': max(0, 30-pos), 'negative_missing': max(0, 60-neg),
                                 'category_missing': {c: max(0, 5-n) for c, n in categories.items()}})
    result = {'status': 'unavailable', 'decision': 'retain current', 'counts': counts, 'problems': problems}
    if problems:
        return result
    tuning = data['tuning']
    candidates = []
    tuning_results = {}
    for method in ('current', 'difference'):
        for threshold in THRESHOLDS:
            by_layer = {layer: metrics([r for r in tuning if r['layer'] == layer], method, threshold) for layer in LAYERS}
            tuning_results[f'{method}:{threshold}'] = by_layer
            if all(m['negatives'] and m['positives'] and m['fp'] * 10 <= m['negatives'] for m in by_layer.values()):
                minimum = min(Fraction(m['tp'], m['positives']) for m in by_layer.values())
                candidates.append((minimum, method == 'current', -threshold, method, threshold))
    result['tuning'] = tuning_results
    if not candidates:
        result.update(status='completed', reason='no tuning candidate meets every layer FPR limit')
        return result
    _, _, _, method, threshold = max(candidates)
    control_threshold = 50 if method == 'current' else threshold
    evaluation = data['evaluation']
    comparison = {}
    accepted = True
    for layer in LAYERS:
        rows = [r for r in evaluation if r['layer'] == layer]
        candidate = metrics(rows, method, threshold)
        control = metrics(rows, 'current', control_threshold)
        comparison[layer] = {'candidate_all': candidate, 'control_all': control,
                             'candidate_extracted': metrics(rows, method, threshold, True),
                             'control_extracted': metrics(rows, 'current', control_threshold, True)}
        for m in comparison[layer].values():
            if any(m[k][1] == 0 for k in ('precision', 'recall', 'fpr')):
                problems.append({'split': 'evaluation', 'layer': layer, 'reason': 'zero denominator'})
        accepted &= (candidate['fp'] * 10 <= candidate['negatives'] and
                     candidate['tp'] * 5 >= candidate['positives'] * 4 and
                     candidate['fp'] < control['fp'] and candidate['tp'] >= control['tp'])
    result.update(status='unavailable' if problems else 'completed', selected={'method': method, 'threshold': threshold},
                  control={'method': 'current', 'threshold': control_threshold}, comparison=comparison)
    if accepted and not problems:
        result['decision'] = 'candidate for future change'
    return result


def main():
    try:
        data = json.load(sys.stdin)
        if not isinstance(data, dict):
            raise ValueError('input must be an object')
        print(json.dumps(evaluate(data), ensure_ascii=False, sort_keys=True, indent=2))
    except (ValueError, KeyError, TypeError, json.JSONDecodeError) as exc:
        print(json.dumps({'status': 'unavailable', 'decision': 'retain current', 'error': str(exc)}))
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
