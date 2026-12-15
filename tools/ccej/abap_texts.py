"""The texts of the CCBJI programs a user reads, found in the ABAP source.

A text is a literal ('...', `...`) or a string template (|...{ expr }...|).
parse() reads the source the way ABAP does - comments, the three kinds of
literal with their escapes, templates with nested expressions - into a tree;
units() names what is to be translated, render() writes the source again
with the Japanese beside the English. Used by gen_bp_maint.py (which puts
the translations of texts_ja.json into the programs) and audit_texts_ja.py.

A template is one unit: its text with the expressions numbered,
"Bank key {1} does not exist for country {2}". The Japanese may put the
numbers in another order.
"""
import re


class Node:
    __slots__ = ('kind', 'text', 'parts', 'sym')

    def __init__(self, kind, text='', parts=None, sym=False):
        self.kind, self.text, self.parts, self.sym = kind, text, parts or [], sym


def parse(src):
    """[Node]: kind 'code' (anything else, comments too), 'q' '...', 'b' `...`,
    'tpl' with parts [('txt', str) | ('expr', [Node])]."""
    n = len(src)

    def lit(i, q):
        j = i + 1
        while True:
            if src[j] == q:
                if src[j + 1:j + 2] == q:
                    j += 2
                    continue
                return j
            j += 1

    def template(i):
        parts, seg = [], i
        while True:
            c = src[i]
            if c == '\\':
                i += 2
            elif c == '{':
                parts.append(('txt', src[seg:i]))
                nodes, i = seq(i + 1, True)
                parts.append(('expr', nodes))
                seg = i
            elif c == '|':
                parts.append(('txt', src[seg:i]))
                return Node('tpl', parts=parts), i + 1
            else:
                i += 1

    def seq(i, inner):
        nodes, start, bol = [], i, not inner

        def flush(j):
            if j > start:
                nodes.append(Node('code', src[start:j]))

        while i < n:
            c = src[i]
            if inner and c == '}':
                flush(i)
                return nodes, i + 1
            if c == '\n':
                bol = True
                i += 1
                continue
            if (bol and c == '*') or c == '"':
                j = src.find('\n', i)
                i = n if j < 0 else j
                continue
            if c not in ' \t':
                bol = False
            if c in "'`":
                flush(i)
                j = lit(i, c)
                # 'text'(001): a text symbol - translated in the text pool already
                sym = bool(re.match(r'\(\w{3}\)', src[j + 1:j + 6]))
                nodes.append(Node('q' if c == "'" else 'b', src[i + 1:j], sym=sym))
                i = start = j + 1
            elif c == '|':
                flush(i)
                node, i = template(i + 1)
                nodes.append(node)
                start = i
            else:
                i += 1
        flush(n)
        return nodes, n

    return seq(0, False)[0]


WORD = re.compile(r'[a-z]{2,}')
# Texts in capitals only, which the rule "has a word in lower case" does not see.
EXTRA = {'TEST RUN -'}


def canon(node):
    """The unit's text: a literal as it is, a template with {1} {2} for its expressions."""
    if node.kind != 'tpl':
        return node.text
    out, k = [], 0
    for kind, v in node.parts:
        if kind == 'txt':
            out.append(v)
        else:
            k += 1
            out.append('{%d}' % k)
    return ''.join(out)


def is_text(node):
    """Looks like something a user reads (not a name, a path or XML)."""
    if node.kind == 'code' or node.sym:
        return False
    t = canon(node) if node.kind != 'tpl' else ''.join(v for k, v in node.parts if k == 'txt')
    t = t.strip()
    if t in EXTRA:
        return True
    if len(t) < 2 or not WORD.search(t):
        return False
    if 'xmlns' in t or '="' in t or '</' in t or '/>' in t or '&' in t and ';' in t and ' ' not in t \
       or t.startswith(('xl/', 'docProps', '_rels', 'http', '[Content', '<')):
        return False
    if node.kind == 'tpl':
        return True
    if ' ' not in t and re.fullmatch(r'[A-Za-z0-9_\-/.=>~*@:(),]+', t):
        # one word: a name, a path, a component - unless it is a plain English word
        return bool(re.fullmatch(r'[A-Z]?[a-z]+', t)) and node.kind != 'q'
    return True


def walk(nodes):
    """Every literal and template, inner ones first."""
    for nd in nodes:
        if nd.kind == 'tpl':
            for kind, v in nd.parts:
                if kind == 'expr':
                    yield from walk(v)
            yield nd
        elif nd.kind in 'qb':
            yield nd


def units(src):
    """The distinct texts of a source, in order of appearance."""
    seen, out = set(), []
    for nd in walk(parse(src)):
        if is_text(nd):
            c = canon(nd)
            if c not in seen:
                seen.add(c)
                out.append((nd.kind, c))
    return out


# ---- the Japanese beside the English -----------------------------------------
# A text with a translation becomes
#     COND string( WHEN lcl_t=>ja = abap_true THEN <Japanese> ELSE <English> )
# The Japanese is not written into the source as characters: the source stays
# ASCII (it is copied by hand into SE38 as well), and LCL_T holds the texts as
# UTF-8 in hexadecimal, decoded once when the logon language is Japanese.
# <Japanese> of a literal is lcl_t=>j( n ); of a template it is its pieces and
# the template's own expressions, joined:  lcl_t=>j( 12 ) && |{ lv_x }| && ...
MAXLINE = 255


def translate(src, ja, ignore=()):
    """-> (source with the Japanese beside every text, [Japanese pieces])."""
    pieces, index = [], {}

    def pid(text):
        if text not in index:
            pieces.append(text)
            index[text] = len(pieces)
        return index[text]

    def cond(japanese, english):
        return f'COND string( WHEN lcl_t=>ja = abap_true\nTHEN {japanese}\nELSE {english} )'

    def r(nodes):
        out = []
        for nd in nodes:
            if nd.kind == 'code':
                out.append(nd.text)
            elif nd.kind in 'qb':
                q = "'" if nd.kind == 'q' else '`'
                orig = q + nd.text + q
                t = ja.get(nd.text) if is_text(nd) and nd.text not in ignore else None
                out.append(cond(f'lcl_t=>j( {pid(t)} )', orig) if t else orig)
            else:
                exprs = ['{' + r(v) + '}' for k, v in nd.parts if k == 'expr']
                it = iter(exprs)
                en = '|' + ''.join(v if k == 'txt' else next(it) for k, v in nd.parts) + '|'
                t = ja.get(canon(nd)) if is_text(nd) else None
                if not t:
                    out.append(en)
                    continue
                ops = []
                for tok in re.split(r'(\{\d+\})', t):
                    if re.fullmatch(r'\{\d+\}', tok):
                        ops.append('|' + exprs[int(tok[1:-1]) - 1] + '|')
                    elif tok:
                        ops.append(f'lcl_t=>j( {pid(tok)} )')
                out.append(cond(' &&\n'.join(ops), en))
        return ''.join(out)

    return r(parse(src)), pieces


def class_source(pieces):
    """LCL_T: the Japanese pieces, UTF-8 in hexadecimal, and what reads them."""
    per = 150                                   # statements per LOAD method
    loads = [pieces[i:i + per] for i in range(0, len(pieces), per)] or [[]]
    L = ['*----------------------------------------------------------------------*',
         '* LCL_T - the Japanese texts of the list, the part names and the messages',
         '*   Generated from tools/ccej/texts_ja.json (gen_bp_maint.py). A text of',
         '*   the program stands in the source in English; where it has a Japanese',
         '*   text the source says COND string( WHEN lcl_t=>ja ... THEN <Japanese>',
         '*   ELSE <English> ). The Japanese texts are kept here as UTF-8 in',
         '*   hexadecimal, so the source is plain ASCII and can be copied by hand;',
         '*   they are decoded once, and only when the logon language is Japanese.',
         '*   A text that cannot be decoded switches the whole list to English -',
         '*   never half and half.',
         '*----------------------------------------------------------------------*',
         'CLASS lcl_t DEFINITION FINAL.',
         '  PUBLIC SECTION.',
         '    CLASS-DATA ja TYPE abap_bool READ-ONLY.',
         '    CLASS-METHODS class_constructor.',
         '    "! The Japanese text number I.',
         '    CLASS-METHODS j',
         '      IMPORTING i         TYPE i',
         '      RETURNING VALUE(rv) TYPE string.',
         '  PRIVATE SECTION.',
         '    CLASS-DATA mt TYPE string_table.',
         '    CLASS-METHODS a',
         '      IMPORTING h TYPE string.']
    L += [f'    CLASS-METHODS load{n + 1}.' for n in range(len(loads))]
    L += ['ENDCLASS.', '', 'CLASS lcl_t IMPLEMENTATION.', '',
          '  METHOD class_constructor.',
          '    CLEAR mt.',
          "    ja = xsdbool( sy-langu = 'J' ).",
          '    IF ja = abap_false.',
          '      RETURN.',
          '    ENDIF.']
    L += [f'    load{n + 1}( ).' for n in range(len(loads))]
    L += [f'    IF lines( mt ) <> {len(pieces)}.',
          '      ja = abap_false.',
          '    ENDIF.',
          '  ENDMETHOD.', '',
          '  METHOD j.',
          '    READ TABLE mt INTO rv INDEX i.',
          '    IF sy-subrc <> 0.',
          '      CLEAR rv.',
          '    ENDIF.',
          '  ENDMETHOD.', '',
          '  METHOD a.',
          '    DATA lv_x TYPE xstring.',
          '    CLEAR lv_x.',
          '    TRY.',
          '        lv_x = h.',
          '        APPEND cl_abap_conv_codepage=>create_in( codepage = `UTF-8` )->convert( lv_x ) TO mt.',
          '      CATCH cx_root.',
          '        " One text short: CLASS_CONSTRUCTOR counts them and stays with English.',
          '        RETURN.',
          '    ENDTRY.',
          '  ENDMETHOD.']
    for n, chunk in enumerate(loads):
        L += ['', f'  METHOD load{n + 1}.']
        for t in chunk:
            hx = t.encode('utf-8').hex().upper()
            parts = [hx[i:i + 180] for i in range(0, len(hx), 180)]
            L.append('    a( `' + '` &&\n       `'.join(parts) + '` ).')
        L.append('  ENDMETHOD.')
    L += ['', 'ENDCLASS.', '']
    return '\n'.join(L) + '\n'


def apply(src, table):
    """The program with its Japanese texts: every text translated, LCL_T before the first class."""
    out, pieces = translate(src, table['ja'], set(table.get('ignore', ())))
    m = re.search(r'^(\*-+\*\n\*[^\n]*\n(?:\*[^\n]*\n)*)?CLASS ', out, re.M)
    if not m:
        raise SystemExit('no class in the source to put LCL_T before')
    out = out[:m.start()] + class_source(pieces) + '\n' + out[m.start():]
    long = [(n + 1, len(l)) for n, l in enumerate(out.split('\n')) if len(l) > MAXLINE]
    if long:
        raise SystemExit(f'line {long[0][0]} of the program has {long[0][1]} characters - ABAP takes {MAXLINE}')
    return out
