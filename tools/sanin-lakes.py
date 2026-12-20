"""Export the selected MLIT W09 lakes for the terrain compiler."""
import json
import xml.etree.ElementTree as ET
from zipfile import ZipFile

with ZipFile('w09.zip') as archive:
    data = ET.fromstring(archive.read('W09-05-g.xml'))
gml = '{http://www.opengis.net/gml/3.2}'
href = '{http://www.w3.org/1999/xlink}href'
nodes = {e.attrib[gml+'id']: e for e in data if gml+'id' in e.attrib}
lakes = []
for lake in data.findall('{*}Lake'):
    name = lake.findtext('{*}lakeName')
    if name not in ('中海', '宍道湖'):
        continue
    shape = nodes[lake.find('{*}bounds').attrib[href][1:]]
    for patch in shape.iter(gml+'PolygonPatch'):
        rings = []
        for ring in patch.iter(gml+'Ring'):
            coords = []
            for member in ring:
                curve = nodes[member.attrib[href][1:]]
                reverse = curve.tag == gml+'OrientableCurve'
                if reverse:
                    curve = nodes[curve.find(gml+'baseCurve').attrib[href][1:]]
                v = iter(map(float, curve.findtext('.//'+gml+'posList').split()))
                points = [[lon, lat] for lat, lon in zip(v, v)]
                coords.extend(points[::-1] if reverse else points)
            rings.append(coords)
        print(name, len(rings[0]), rings[0][0])
        lakes.append(dict(type='Polygon', coordinates=rings))
assert len(lakes) >= 2
with open('sanin-lakes.json','w') as f:
    json.dump(lakes, f)
