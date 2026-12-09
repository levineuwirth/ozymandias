"""The fixture's static figure (.figure): an SVG on stdout, drawn in black
for the build to recolour, from the standard library alone. It opens as
matplotlib's files do, with an XML declaration, a DOCTYPE, a comment and
a global style rule, none of which an HTML page may carry as they are."""

print('<?xml version="1.0" encoding="utf-8" standalone="no"?>\n'
      '<!DOCTYPE svg PUBLIC "-//W3C//DTD SVG 1.1//EN"\n'
      '  "http://www.w3.org/Graphics/SVG/1.1/DTD/svg11.dtd">\n'
      '<!-- Created with the golden fixture -->\n'
      '<svg xmlns="http://www.w3.org/2000/svg" width="120pt" height="60pt" viewBox="0 0 120 60">'
      '<style type="text/css">*{stroke-linejoin: round; stroke-linecap: butt}</style>'
      '<polyline points="10,50 40,20 70,35 110,10" fill="none" stroke="#000000"/></svg>')
