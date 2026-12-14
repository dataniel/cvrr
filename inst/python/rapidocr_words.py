# The words of a page, read by RapidOCR, in the form of tesseract's ocr_data():
# word, confidence (0 to 100) and bbox, "x1,y1,x2,y2" in pixels.
#
# RapidOCR finds lines, and boxes for the words in them only where it has them
# for every line of the page; otherwise its word results come in another form,
# and need not be one to a line. So the words' own boxes are taken where the
# whole page has them, and elsewhere a line's box is shared out among its
# words by their length. The lines' boxes are always there.
from rapidocr import RapidOCR

engine = RapidOCR(params={"Global.log_level": "critical"})


def _word_ok(item):
    return (isinstance(item, (list, tuple)) and len(item) == 3 and isinstance(item[0], str)
            and item[2] is not None and len(item[2]) >= 4)


def _line_ok(line):
    return isinstance(line, (list, tuple)) and len(line) > 0 and all(_word_ok(i) for i in line)


def read(path, engine=engine):
    r = engine(path, return_word_box=True)
    w, c, b = [], [], []
    if r.boxes is None or r.txts is None:
        return {"word": w, "confidence": c, "bbox": b}
    words = r.word_results
    own = (words is not None and len(words) == len(r.txts) and all(_line_ok(l) for l in words))
    for i, txt in enumerate(r.txts):
        if own:
            for t, s, q in words[i]:
                t = t.strip()
                if not t:
                    continue
                xs = [p[0] for p in q]; ys = [p[1] for p in q]
                w.append(t); c.append(100.0 * float(s))
                b.append("%d,%d,%d,%d" % (min(xs), min(ys), max(xs), max(ys)))
            continue
        q = r.boxes[i]
        xs = [p[0] for p in q]; ys = [p[1] for p in q]
        x1, x2, y1, y2 = min(xs), max(xs), min(ys), max(ys)
        n = max(1, len(txt))
        at = 0
        for t in txt.split(" "):
            if t:
                a = x1 + (x2 - x1) * at / n
                e = x1 + (x2 - x1) * (at + len(t)) / n
                w.append(t); c.append(100.0 * float(r.scores[i]))
                b.append("%d,%d,%d,%d" % (a, y1, e, y2))
            at += len(t) + 1
    return {"word": w, "confidence": c, "bbox": b}
