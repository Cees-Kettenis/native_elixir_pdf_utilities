"""Generate the Milestone 5 fixtures with pypdf and Pillow.

uv run --no-project --with pypdf==7.2.0 --with pillow==13.0.0 \
  python scripts/fixtures/generate-page-content.py
"""
from io import BytesIO
from pathlib import Path
from struct import pack

from PIL import Image, ImageCms, ImageDraw
from pypdf import PdfWriter
from pypdf.generic import (
    ArrayObject, BooleanObject, DictionaryObject, EncodedStreamObject,
    FloatObject, NameObject, NumberObject, PdfObject, TextStringObject,
)

DESTINATION = Path(__file__).resolve().parents[2] / "test/fixtures/pdf_page_content"


def name(value):
    return NameObject("/" + value)


def dictionary(**values):
    return DictionaryObject({name(key): pdf(value) for key, value in values.items()})


def pdf(value):
    if isinstance(value, PdfObject):
        return value
    if isinstance(value, bool):
        return BooleanObject(value)
    if isinstance(value, int):
        return NumberObject(value)
    if isinstance(value, float):
        return FloatObject(value)
    if isinstance(value, str):
        return TextStringObject(value)
    if isinstance(value, list):
        return ArrayObject([pdf(entry) for entry in value])
    return value


def stream(writer, data, **values):
    value = EncodedStreamObject()
    value._data = data
    value.update(dictionary(**values))
    return writer._add_object(value)


def writer():
    document = PdfWriter()
    document.pdf_header = "%PDF-1.7"
    return document


def cjk_fixture(collection, encoding, face, text, supplement):
    document = writer()
    descriptor = document._add_object(dictionary(
        Type=name("FontDescriptor"), FontName=name(face), Flags=6,
        FontBBox=[-200, -250, 1200, 1000], ItalicAngle=0, Ascent=880,
        Descent=-120, CapHeight=700, StemV=80,
    ))
    descendant = document._add_object(dictionary(
        Type=name("Font"), Subtype=name("CIDFontType0"), BaseFont=name(face),
        CIDSystemInfo=dictionary(Registry="Adobe", Ordering=collection, Supplement=supplement),
        FontDescriptor=descriptor, DW=1000, DW2=[880, -1000],
    ))

    for mode in ("H", "V"):
        page = document.add_blank_page(200, 200)
        font = document._add_object(dictionary(
            Type=name("Font"), Subtype=name("Type0"), BaseFont=name(f"{face}-{encoding}-{mode}"),
            Encoding=name(f"{encoding}-{mode}"), DescendantFonts=[descendant],
        ))
        page[name("Resources")] = dictionary(Font=dictionary(F1=font))
        first, second = [character.encode("utf-16-be").hex() for character in text]
        page[name("Contents")] = stream(document, f"BT /F1 20 Tf 1 0 0 1 92 130 Tm <{first}> Tj <{second}> Tj ET".encode())

    document.write(DESTINATION / f"cjk-{collection.lower()}.pdf")


def image_bytes(image, encoding, **options):
    buffer = BytesIO()
    image.save(buffer, encoding, **options)
    return buffer.getvalue()


def jbig2_mmr(width, height, fax):
    def segment(number, kind, data):
        return pack(">IBBBI", number, kind, 0, 1, len(data)) + data

    page = pack(">IIIIBH", width, height, 0, 0, 0, 0)
    region = pack(">IIIIBB", width, height, 0, 0, 0, 1) + fax
    return segment(1, 48, page) + segment(2, 38, region)


def scan_and_colour_fixture(profile):
    document = writer()
    page = document.add_blank_page(240, 240)
    image = Image.new("RGB", (16, 16), (186, 222, 230))
    draw = ImageDraw.Draw(image)
    draw.rectangle((1, 1, 6, 11), fill=(18, 60, 90))
    draw.rectangle((8, 9, 15, 15), fill=(225, 100, 25))
    bw = image.convert("L").point(lambda value: 255 if value > 160 else 0, "1")
    tiff_bytes = image_bytes(bw, "TIFF", compression="group4")
    with Image.open(BytesIO(tiff_bytes)) as tiff:
        (offset,), (size,) = tiff.tag_v2[273], tiff.tag_v2[279]
    fax_data = tiff_bytes[offset:offset + size]

    def raster(data, bits=8, color=name("DeviceRGB"), **options):
        return stream(document, data, Type=name("XObject"), Subtype=name("Image"),
                      Width=16, Height=16, BitsPerComponent=bits, ColorSpace=color, **options)

    icc = stream(document, profile, N=3, Alternate=name("DeviceRGB"))
    jpeg = raster(image_bytes(image, "JPEG", quality=92), color=[name("ICCBased"), icc],
                  Filter=name("DCTDecode"), Decode=[0, 1, 0, 1, 0, 1])
    fax = raster(fax_data, bits=1, color=name("DeviceGray"), Filter=name("CCITTFaxDecode"),
                 DecodeParms=dictionary(K=-1, Columns=16, Rows=16, BlackIs1=False))
    jbig = raster(jbig2_mmr(16, 16, fax_data), bits=1, color=name("DeviceGray"), Filter=name("JBIG2Decode"))
    jpx = raster(image_bytes(image, "JPEG2000"), Filter=name("JPXDecode"))

    palette = stream(document, bytes([220, 20, 20, 20, 100, 220]))
    mask = raster(bytes([120, 225] * 128), color=name("DeviceGray"))
    indexed = raster(bytes([0b00111100, 0b00001111] * 16), bits=1,
                     color=[name("Indexed"), name("DeviceRGB"), 1, palette], Mask=[0, 0])
    translucent = raster(image.tobytes(), SMask=mask)
    spot = [name("Separation"), name("FixtureSpot"), name("DeviceCMYK"),
            dictionary(FunctionType=2, Domain=[0, 1], C0=[0, 0, 0, 0], C1=[0, 1, 0.8, 0], N=1)]
    calibrated = [name("CalRGB"), dictionary(WhitePoint=[0.9505, 1, 1.089], Gamma=[2.2, 2.2, 2.2])]
    group = stream(
        document,
        b"/Cal cs .3 .6 .8 sc 0 0 40 40 re f /Blend gs /Spot cs 1 scn 12 12 28 28 re f",
        Type=name("XObject"), Subtype=name("Form"), BBox=[0, 0, 40, 40],
        Group=dictionary(S=name("Transparency"), CS=[name("ICCBased"), icc], I=True),
        Resources=dictionary(ColorSpace=dictionary(Cal=calibrated, Spot=spot),
                             ExtGState=dictionary(Blend=dictionary(BM=name("Multiply"), ca=0.65))),
    )
    page[name("Resources")] = dictionary(XObject=dictionary(
        DCT=jpeg, Fax=fax, JBIG=jbig, JPX=jpx, Indexed=indexed, Soft=translucent, Blend=group))
    drawings = [
        f"q 52 0 0 52 {10 + (index % 3) * 72} {144 - (index // 3) * 65} cm /{resource} Do Q"
        for index, resource in enumerate(("DCT", "Fax", "JBIG", "JPX", "Indexed", "Soft"))
    ]
    page[name("Contents")] = stream(document, ("\n".join(drawings) + "\nq 1 0 0 1 10 18 cm /Blend Do Q").encode())
    document.write(DESTINATION / "encoded-scans-and-colour.pdf")


def forms_fixture():
    document = writer()
    first = document.add_blank_page(240, 240)
    second = document.add_blank_page(240, 240)
    font = document._add_object(dictionary(
        Type=name("Font"), Subtype=name("Type1"), BaseFont=name("Helvetica")))
    fields = []

    def field(title, kind, flags, positions, **options):
        field_ref = document._add_object(dictionary(
            T=title, FT=name(kind), Ff=flags, DA=TextStringObject("/Helvetica 12 Tf 0 g"), **options))
        widgets = []
        for page, rect, rotation in positions:
            widget = document._add_object(dictionary(
                Type=name("Annot"), Subtype=name("Widget"), P=page.indirect_reference, F=4,
                Rect=rect, MK=dictionary(R=rotation), Parent=field_ref,
            ))
            page.setdefault(name("Annots"), ArrayObject()).append(widget)
            widgets.append(widget)
        field_ref.get_object()[name("Kids")] = pdf(widgets)
        fields.append(field_ref)

    field("code", "Tx", 1 << 24,
          [(first, [10, 160, 150, 190], 0), (second, [150, 20, 184, 150], 90)],
          MaxLen=6, Q=1, V="OLD")
    field("selection", "Ch", (1 << 17) | (1 << 18),
          [(first, [10, 100, 180, 130], 180)], Opt=[["A", "Alpha"], ["B", "Beta"]], V="A")
    field("plain", "Tx", 0, [(second, [20, 20, 60, 170], -90)])
    document.root_object[name("AcroForm")] = document._add_object(dictionary(
        Fields=fields, DR=dictionary(Font=dictionary(Helvetica=font)), DA="/Helvetica 12 Tf 0 g"))
    document.write(DESTINATION / "rotated-form-fields.pdf")


if __name__ == "__main__":
    for parameters in (
        ("Japan1", "UniJIS-UTF16", "HeiseiMin-W3", "日本", 6),
        ("GB1", "UniGB-UTF16", "STSong-Light", "中文", 5),
        ("CNS1", "UniCNS-UTF16", "MSung-Light", "繁體", 7),
        ("Korea1", "UniKS-UTF16", "HYSMyeongJo-Medium", "한글", 2),
    ):
        cjk_fixture(*parameters)

    # Fix the profile creation timestamp to keep generated fixture bytes stable.
    srgb = bytearray(ImageCms.ImageCmsProfile(ImageCms.createProfile("sRGB")).tobytes())
    srgb[24:36] = pack(">6H", 2026, 1, 1, 0, 0, 0)
    srgb = bytes(srgb)
    (DESTINATION / "srgb.icc").write_bytes(srgb)
    scan_and_colour_fixture(srgb)
    forms_fixture()
