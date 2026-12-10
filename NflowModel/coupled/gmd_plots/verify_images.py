"""Check each PNG's original GMD size, complete chunks and checksums; record SHA-256."""
import csv, hashlib, struct, sys, zlib
from pathlib import Path

ref, out = Path(sys.argv[1]), Path(sys.argv[2])
with ref.open(encoding="utf-8") as stream:
    decl = list(csv.DictReader(stream))
assert len(decl)==40 and {p.name for p in out.glob("*.png")}=={r["filename"] for r in decl}, "Missing/extra GMD figures"
def inspect(p,w,h):
    data=p.read_bytes(); pos=8; seen_data=False
    assert data[:8]==b"\x89PNG\r\n\x1a\n"
    while pos<len(data):
        n,kind=struct.unpack(">I4s",data[pos:pos+8]); body=data[pos+8:pos+8+n]
        crc,=struct.unpack(">I",data[pos+8+n:pos+12+n])
        assert len(body)==n and crc==zlib.crc32(kind+body)&0xffffffff, (p,kind)
        if pos==8: assert kind==b"IHDR" and struct.unpack(">II",body[:8])==(w,h),(p,"wrong GMD dimensions")
        seen_data |= kind==b"IDAT" and n>0
        pos+=12+n
        if kind==b"IEND": assert n==0 and pos==len(data) and seen_data; break
    else: raise ValueError(f"incomplete image: {p}")
    return len(data),hashlib.sha256(data).hexdigest()
with (out/"figures_manifest.csv").open("x",newline="",encoding="utf-8") as manifest:
    wr=csv.writer(manifest);wr.writerow(["filename","width","height","bytes","sha256"])
    for row in decl:
        f=row["filename"]; w,h=int(row["width"]),int(row["height"])
        wr.writerow([f,w,h,*inspect(out/f,w,h)])
print("Verified 40 full PNGs, original filenames, sizes and checksums.")
