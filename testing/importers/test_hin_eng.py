"""Check the UW-Hindi header and grouping without downloading the dictionary."""

import importlib.util
import tempfile
import unittest
from datetime import date
from pathlib import Path
from unittest.mock import patch
from xml.etree import ElementTree

IMPORTER = Path(__file__).resolve().parents[2] / 'importers/hin-eng'
spec = importlib.util.spec_from_file_location('hin_eng', IMPORTER / 'hin-eng.py')
hin_eng = importlib.util.module_from_spec(spec)
spec.loader.exec_module(hin_eng)
NS = {'': 'http://www.tei-c.org/ns/1.0'}


def import_records(*lines):
    with tempfile.TemporaryDirectory() as tmp:
        source = Path(tmp) / 'words.txt'
        source.write_text('\n'.join(lines), encoding='utf-8')
        output = Path(tmp) / 'hin-eng.tei'
        with patch.multiple(hin_eng, DICTFOLDER=tmp, TEI_FILE=IMPORTER / 'header.tei',
                            OUTPUT_FILE=output):
            hin_eng.run()
        return ElementTree.parse(output)


class ImportTests(unittest.TestCase):
    def test_source_edition_and_import_date(self):
        with patch.object(hin_eng, 'date', create=True) as clock:
            clock.today.return_value = date(2028, 2, 29)
            doc = import_records('[शब्द]{}"word"(N,M)<H,0,0>;')
        self.assertEqual(doc.findtext('.//title', namespaces=NS), 'Hindi-English FreeDict dictionary')
        self.assertEqual(doc.findtext('.//edition', namespaces=NS), '2013.10.03')
        self.assertEqual(doc.find('.//sourceDesc/p/ref', NS).get('target'), hin_eng.URL)
        change, = doc.findall('.//revisionDesc/change', NS)
        self.assertEqual(change.get('n'), '2013.10.03')
        self.assertEqual(change.get('when'), '2026-10-07')
        self.assertEqual(doc.findtext('.//fileDesc/extent', namespaces=NS), '1 headword')
        published = doc.find('.//publicationStmt/date', NS)
        self.assertEqual(published.text, '2028-02-29')
        self.assertEqual(published.get('when'), published.text)

    def test_count_grouped_headwords_instead_of_translations(self):
        doc = import_records('[भाषा]{}"lang',
                             'uage(icl>communication)"(N.F)<H,0,0>;a language',
                             '[भाषा]{}"speech"(N,F)<H,0,0>;',
                             '[शब्द]{}"word"(N,M)<H,0,0>;',
                             '[]{}"missing"(N,M)<H,0,0>;')
        self.assertEqual(doc.findtext('.//fileDesc/extent', namespaces=NS), '2 headwords')
        first, second = doc.findall('.//{*}entry')
        translations = first.findall(".//{*}cit[@type='trans']/{*}quote")
        self.assertEqual([q.text for q in translations], ['language', 'speech'])
        self.assertEqual(first.findtext('.//{*}usg'), 'icl>communication')
        self.assertEqual(first.findtext(".//{*}cit[@type='example']/{*}quote"), 'a language')
        self.assertEqual(second.findtext('.//{*}quote'), 'word')
