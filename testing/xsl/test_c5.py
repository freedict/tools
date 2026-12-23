"""Exercise translation separators and sense numbering through the TEI-to-DICT transform."""

from pathlib import Path
import unittest

from lxml import etree


ROOT = Path(__file__).resolve().parents[2]
NS = 'http://www.tei-c.org/ns/1.0'


def citation(kind, word):
    return f'<cit type="{kind}"><quote>{word}</quote></cit>'


class C5EntryTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        sheet = etree.parse(str(ROOT / 'xsl/tei2c5.xsl'), etree.XMLParser(no_network=True))
        cls.transform = etree.XSLT(sheet, access_control=etree.XSLTAccessControl.DENY_ALL)

    def rendered_entry(self, children):
        body = f'<entry><form><orth>sample</orth></form>{children}</entry>'
        doc = etree.fromstring(f'<TEI xmlns="{NS}"><text><body>{body}</body></text></TEI>'.encode())
        return bytes(self.transform(doc)).decode().rsplit('_____\n\n', 1)[1]

    def test_mixed_translations(self):
        cites = [citation(t, w) for t, w in [('translation', 'A'), ('translation', 'B'),
                 ('trans', 'C'), ('translation', 'D'), ('example', 'sample'), ('trans', 'E')]]
        self.assertEqual(self.rendered_entry('<sense>' + ''.join(cites) + '</sense>'),
                         'sample\nsample\nABC, D\n      "sample" , E\n')

    def test_nested_example_restarts_separators(self):
        inner = citation('translation', 'B') + citation('trans', 'C') + citation('translation', 'D')
        example = '<cit type="example"><quote>a</quote>' + inner + '</cit>'
        self.assertEqual(self.rendered_entry('<sense>' + example + '</sense>'),
                         'sample\nsample\n\n      "a"  - B - C, D\n')

    def test_citations_under_other_markup(self):
        cites = citation('translation', 'A') + citation('trans', 'B') + citation('translation', 'C')
        self.assertEqual(self.rendered_entry('<sense><p>' + cites + '</p></sense>'),
                         'sample\nsample\nAB, C\n')

    def test_explicit_and_nested_sense_numbers_with_notes(self):
        children = ('<note type="hint">hint</note><sense n="marked">' + citation('trans', 'Café') +
                    '</sense><note type="hint">next</note><sense><sense>' + citation('trans', 'β') +
                    '</sense><sense>' + citation('trans', 'два') + '</sense></sense>')
        self.assertEqual(self.rendered_entry(children),
                         'sample\nsample\n (hint)marked. Café (next)\n4.  1. β\n 2. два\n')

    def test_wide_translation_group(self):
        words = [f'word {n}' for n in range(512)]
        children = '<sense>' + ''.join(citation('trans', w) for w in words) + '</sense>'
        self.assertEqual(self.rendered_entry(children),
                         'sample\nsample\n' + ', '.join(words) + '\n')
