import copy
import unittest
import evaluate as e


def fixture():
    data = {}
    for split in ('tuning', 'evaluation'):
        rows = []
        for layer in e.LAYERS:
            for i in range(90):
                positive = i < 30
                categories = list(e.POSITIVE if positive else e.NEGATIVE)
                rows.append({'id': f'{layer}-{i}', 'layer': layer,
                    'spans': [{'document': f'{split}-{layer}-{i}-{j}', 'origin': f'{split}-{layer}-{i}-{j}', 'start': 0, 'end': 3} for j in range(2)],
                    'ratings': [{'rater': name, 'label': positive, 'reason': 'synthetic'} for name in ('a', 'b')],
                    'categories': categories, 'extracted': True,
                    'scores': {'current': 80 if positive or i < 40 else 0, 'difference': 80 if positive else 0}})
        data[split] = rows
    return data


class AccuracyTest(unittest.TestCase):
    def test_known_metrics_and_extraction(self):
        rows = [{'label': True, 'extracted': True, 'scores': {'current': 80}},
                {'label': True, 'extracted': False, 'scores': {'current': 80}},
                {'label': False, 'extracted': True, 'scores': {'current': 80}},
                {'label': False, 'extracted': True, 'scores': {'current': 0}}]
        self.assertEqual(e.metrics(rows, 'current', 50)['precision'], [1, 2])
        self.assertEqual(e.metrics(rows, 'current', 50)['recall'], [1, 2])
        self.assertEqual(e.metrics(rows, 'current', 50)['fpr'], [1, 2])
        self.assertEqual(e.metrics(rows, 'current', 50, True)['recall'], [1, 1])

    def test_unavailable(self):
        result = e.evaluate({})
        self.assertEqual(result['status'], 'unavailable')
        self.assertEqual(result['decision'], 'retain current')
        self.assertEqual(result['counts']['evaluation']['en']['positive'], 0)

    def test_accept_and_control(self):
        result = e.evaluate(fixture())
        self.assertEqual(result['decision'], 'candidate for future change')
        self.assertEqual(result['selected'], {'method': 'difference', 'threshold': 50})
        self.assertEqual(result['comparison']['en']['candidate_all']['recall'], [30, 30])
        self.assertEqual(result['comparison']['en']['control_all']['fpr'], [10, 60])

    def test_overlap_disagreement_and_missing_rater(self):
        data = fixture()
        data['evaluation'][0]['spans'][0]['origin'] = data['tuning'][0]['spans'][0]['origin']
        data['evaluation'][1]['ratings'][1]['label'] = False
        result = e.evaluate(data)
        self.assertEqual(result['status'], 'unavailable')
        self.assertEqual(result['decision'], 'retain current')
        self.assertIn('disagreement', [p['reason'] for p in result['problems']])
        self.assertIn('tuning/evaluation document or origin overlap', [p['reason'] for p in result['problems']])
        data = fixture()
        data['evaluation'][0]['ratings'].pop()
        with self.assertRaises(ValueError):
            e.evaluate(data)

    def test_layer_regression_and_missed_extraction(self):
        data = fixture()
        for row in data['evaluation']:
            if row['layer'] == 'ja' and row['ratings'][0]['label']:
                row['extracted'] = False
        result = e.evaluate(data)
        self.assertEqual(result['decision'], 'retain current')
        self.assertEqual(result['comparison']['ja']['candidate_all']['recall'], [0, 30])

    def test_zero_denominator(self):
        data = fixture()
        for row in data['evaluation']:
            row['scores']['difference'] = 0
        result = e.evaluate(data)
        self.assertEqual(result['status'], 'unavailable')
        self.assertEqual(result['decision'], 'retain current')

    def test_each_layer_must_reduce_false_positives(self):
        data = fixture()
        for row in data['evaluation']:
            if row['layer'] == 'mixed':
                row['scores']['current'] = row['scores']['difference']
        self.assertEqual(e.evaluate(data)['decision'], 'retain current')

    def test_tie_prefers_current_then_lower_threshold(self):
        data = fixture()
        for row in data['tuning']:
            row['scores']['current'] = row['scores']['difference']
        result = e.evaluate(data)
        self.assertEqual(result['selected'], {'method': 'current', 'threshold': 50})
        self.assertEqual(result['control']['threshold'], 50)
        self.assertEqual(result['decision'], 'retain current')


if __name__ == '__main__':
    unittest.main()
