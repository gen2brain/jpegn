package jpegn

import (
	"image"
	"image/color"
	"io"
)

// RowReader decodes a JPEG a band of rows at a time. A baseline image whose
// first scan carries every component is decoded as its rows are read, holding
// a few MCU rows of each component; any other is decoded whole first. Either
// way the rows equal those [Decode] returns with the same [Options] and
// ToRGBA set for a three component image: Gray for one component, RGBA for
// three and CMYK for four. AutoRotate is not applied.
type RowReader struct {
	d             *decoder
	model         color.Model
	bpp           int
	width, height int
	next          int
	err           error

	stream bool
	s      rowStream

	img    []byte
	stride int

	out          []byte
	outY0, outY1 int
	tmp          []byte
}

// rowStream is the state of a baseline scan decoded a row of units at a time.
type rowStream struct {
	p                     scanParams
	unitsPerRow, unitRows int
	total, mcu, end       int
	nextRst               int
	stopped               bool
	rows                  [4]int
	buf                   [4][]byte
	base, have            int
	ctx, batch, emitted   int
	outBlockW, outBlockH  int
	unitHeight            int
}

// NewRowReader prepares to decode the JPEG in data, which it keeps and must
// not change until Close.
func NewRowReader(data []byte, opts ...*Options) (*RowReader, error) {
	d := decoderPool.Get().(*decoder)
	d.reset()
	setOptions(d, opts)
	d.probe = true

	if _, err := d.decode(data, false); err != nil {
		d.reset()
		decoderPool.Put(d)

		return nil, err
	}

	r := &RowReader{d: d, width: d.width, height: d.height}

	switch d.ncomp {
	case 1:
		r.model, r.bpp = color.GrayModel, 1
	case 3:
		r.model, r.bpp = color.RGBAModel, 4
	default:
		r.model, r.bpp = color.CMYKModel, 4
	}

	if r.startStream() {
		return r, nil
	}

	ncomp := d.ncomp
	d.reset()
	setOptions(d, opts)
	d.toRGBA = ncomp == 3

	img, err := d.decode(data, false)
	if err != nil {
		r.Close()

		return nil, err
	}

	switch m := img.(type) {
	case *image.Gray:
		r.img, r.stride = m.Pix, m.Stride
	case *image.RGBA:
		r.img, r.stride = m.Pix, m.Stride
	case *image.CMYK:
		r.img, r.stride = m.Pix, m.Stride
	default:
		r.Close()

		return nil, ErrInternal
	}

	r.width, r.height = img.Bounds().Dx(), img.Bounds().Dy()

	return r, nil
}

// setOptions applies the options Decode applies, without ToRGBA and AutoRotate.
func setOptions(d *decoder, opts []*Options) {
	d.toRGBA = false
	d.upsampleMethod = NearestNeighbor
	d.autoRotate = false
	d.scaleDenom = 1

	if len(opts) == 0 || opts[0] == nil {
		return
	}

	d.upsampleMethod = opts[0].UpsampleMethod

	switch s := opts[0].ScaleDenom; {
	case s <= 1:
		d.scaleDenom = 1
	case s <= 2:
		d.scaleDenom = 2
	case s <= 4:
		d.scaleDenom = 4
	default:
		d.scaleDenom = 8
	}
}

// startStream sets the scan up to be decoded as its rows are read, and reports
// whether it can be.
func (r *RowReader) startStream() bool {
	d := r.d
	if !d.atSOS || !d.isBaseline || d.isProgressive {
		return false
	}

	p, err := d.scanHeader()
	if err != nil || p.ss != 0 || p.se != 63 || p.ah != 0 || p.al != 0 {
		return false
	}

	all := 0
	for i := 0; i < p.n; i++ {
		all |= 1 << uint(p.comp[i])
	}

	if all != 1<<uint(d.ncomp)-1 {
		return false
	}

	s := &r.s
	s.p = p
	s.outBlockW, s.outBlockH = 8/d.scaleDenom, 8/d.scaleDenom

	if d.ncomp == 1 {
		c := &d.comp[0]
		s.unitsPerRow, s.unitRows = c.blocksPerLine, c.blocksPerCol
		s.unitHeight = s.outBlockH
		s.rows[0] = s.outBlockH
	} else {
		s.unitsPerRow, s.unitRows = d.mbWidth, d.mbHeight
		s.unitHeight = d.mbSizeY / d.scaleDenom

		for i := 0; i < d.ncomp; i++ {
			s.rows[i] = d.comp[i].ssY * s.outBlockH
		}
	}

	if s.unitRows < 4 {
		return false
	}

	vertical := false
	minRows := s.rows[0]

	for i := 0; i < d.ncomp; i++ {
		c := &d.comp[i]
		if d.ncomp == 4 && (c.ssX != 1 || c.ssY != 1) {
			return false
		}

		if c.height < d.height {
			vertical = true
		}

		minRows = min(minRows, s.rows[i])
	}

	if d.ncomp == 4 && !d.adobeTransformValid {
		return false
	}

	if d.ncomp == 3 {
		s.ctx = 1
		if vertical {
			s.ctx = max(1, (8+minRows-1)/minRows)
		}
	}

	s.batch = max(16, 16*s.ctx)
	capRows := s.batch + 2*s.ctx

	for i := 0; i < d.ncomp; i++ {
		s.buf[i] = make([]byte, capRows*s.rows[i]*d.comp[i].stride)
	}

	s.total = s.unitsPerRow * s.unitRows
	if d.rstInterval > 0 {
		s.end = min(d.rstInterval, s.total)
	}

	for k := 0; k < d.ncomp; k++ {
		d.comp[k].dcPred = 0
	}

	d.eobRun = 0
	r.stream = true

	return true
}

// Width is the width of the rows in pixels.
func (r *RowReader) Width() int { return r.width }

// Height is the number of rows.
func (r *RowReader) Height() int { return r.height }

// ColorModel is the model of the rows: Gray, RGBA or CMYK.
func (r *RowReader) ColorModel() color.Model { return r.model }

// RowBytes is the size of one row.
func (r *RowReader) RowBytes() int { return r.width * r.bpp }

// ReadRows writes as many whole rows as fit in dst, top first, and returns how
// many it wrote. It returns io.EOF once every row has been read.
func (r *RowReader) ReadRows(dst []byte) (int, error) {
	if r.err != nil {
		return 0, r.err
	}

	if r.next >= r.height {
		return 0, io.EOF
	}

	rb := r.RowBytes()
	n := 0

	for len(dst) >= rb && r.next < r.height {
		if !r.stream {
			copy(dst[:rb], r.img[r.next*r.stride:])
		} else {
			if r.next >= r.outY1 {
				if err := r.fill(); err != nil {
					r.err = err

					return n, err
				}
			}

			copy(dst[:rb], r.out[(r.next-r.outY0)*rb:])
		}

		dst = dst[rb:]
		r.next++
		n++
	}

	return n, nil
}

// Next returns the next band of rows, RowBytes apart, and how many there are,
// without copying them; the band is valid until the next call. It returns
// io.EOF once every row has been read.
func (r *RowReader) Next() ([]byte, int, error) {
	if r.err != nil {
		return nil, 0, r.err
	}

	if r.next >= r.height {
		return nil, 0, io.EOF
	}

	rb := r.RowBytes()

	if !r.stream {
		n := min(r.height-r.next, 64)
		if r.stride == rb {
			band := r.img[r.next*rb : (r.next+n)*rb]
			r.next += n

			return band, n, nil
		}

		r.out = grow(r.out, n*rb)
		for k := range n {
			copy(r.out[k*rb:(k+1)*rb], r.img[(r.next+k)*r.stride:])
		}

		r.next += n

		return r.out, n, nil
	}

	if r.next >= r.outY1 {
		if err := r.fill(); err != nil {
			r.err = err

			return nil, 0, err
		}
	}

	band := r.out[(r.next-r.outY0)*rb : (r.outY1-r.outY0)*rb]
	n := r.outY1 - r.next
	r.next = r.outY1

	return band, n, nil
}

// fill decodes and converts the next batch of unit rows.
func (r *RowReader) fill() error {
	d, s := r.d, &r.s
	e0 := s.emitted
	e1 := min(e0+s.batch, s.unitRows)
	lo := max(e0-s.ctx, 0)
	hi := min(e1+s.ctx, s.unitRows)

	if lo > s.base {
		drop := min(lo-s.base, s.have)
		for i := 0; i < d.ncomp; i++ {
			rb := s.rows[i] * d.comp[i].stride
			copy(s.buf[i], s.buf[i][drop*rb:s.have*rb])
		}

		s.base, s.have = lo, s.have-drop
	}

	for i := 0; i < d.ncomp; i++ {
		rb := s.rows[i] * d.comp[i].stride
		clear(s.buf[i][s.have*rb : (hi-s.base)*rb])
		d.comp[i].pixels = s.buf[i]
	}

	s.have = hi - s.base
	d.streamTo(s, hi*s.unitsPerRow)

	var wc [4]component
	for i := 0; i < d.ncomp; i++ {
		wc[i] = d.comp[i]
		wc[i].pixels = s.buf[i][:s.have*s.rows[i]*d.comp[i].stride]
		wc[i].height = min(s.have*s.rows[i], d.comp[i].height-s.base*s.rows[i])
	}

	top := s.base * s.unitHeight
	wh := min(hi*s.unitHeight, r.height) - top
	y0, y1 := e0*s.unitHeight, min(e1*s.unitHeight, r.height)
	rb := r.RowBytes()

	switch d.ncomp {
	case 1:
		r.out = grow(r.out, (y1-y0)*rb)
		for y := y0; y < y1; y++ {
			copy(r.out[(y-y0)*rb:(y-y0+1)*rb], wc[0].pixels[(y-top)*wc[0].stride:])
		}
	case 3:
		r.tmp = grow(r.tmp, wh*rb)
		if err := d.convertComps(&wc, r.tmp, r.width, wh); err != nil {
			return err
		}

		r.out = r.tmp[(y0-top)*rb : (y1-top)*rb]
	default:
		r.tmp = grow(r.tmp, wh*rb)
		d.cmykRows(&wc, r.tmp, rb, r.width, wh)
		r.out = r.tmp[(y0-top)*rb : (y1-top)*rb]
	}

	r.outY0, r.outY1 = y0, y1
	s.emitted = e1

	return nil
}

func grow(b []byte, n int) []byte {
	if cap(b) < n {
		return make([]byte, n)
	}

	return b[:n]
}

// streamTo decodes the units of the scan up to limit, as decodeScanBaseline
// would: an error ends a restart interval, or without restarts the scan.
func (d *decoder) streamTo(s *rowStream, limit int) {
	for s.mcu < limit && !s.stopped {
		if d.rstInterval == 0 {
			if !d.streamUnits(s, limit) {
				s.stopped = true
			}

			continue
		}

		if s.mcu == s.end {
			if !d.resyncToRestart(&s.nextRst) {
				s.stopped = true

				break
			}

			s.end = min(s.mcu+d.rstInterval, s.total)
		}

		if !d.streamUnits(s, min(s.end, limit)) {
			s.mcu = s.end
		}
	}
}

// streamUnits decodes units [s.mcu, stop) and reports false on a decode error.
func (d *decoder) streamUnits(s *rowStream, stop int) (ok bool) {
	defer func() {
		if r := recover(); r != nil {
			if _, isDecode := r.(errDecode); isDecode {
				ok = false

				return
			}

			panic(r)
		}
	}()

	for ; s.mcu < stop; s.mcu++ {
		d.streamUnit(s, s.mcu)
	}

	return true
}

// streamUnit decodes unit i into the window, whose first unit row is s.base.
func (d *decoder) streamUnit(s *rowStream, i int) {
	if s.p.n == 1 {
		c := &d.comp[s.p.comp[0]]
		by, bx := i/c.blocksPerLine, i%c.blocksPerLine
		d.decodeBlock(c, (by-s.base)*s.outBlockH*c.stride+bx*s.outBlockW)

		return
	}

	mbx, mby := i%d.mbWidth, i/d.mbWidth

	for k := 0; k < s.p.n; k++ {
		c := &d.comp[s.p.comp[k]]

		for sby := 0; sby < c.ssY; sby++ {
			for sbx := 0; sbx < c.ssX; sbx++ {
				rowStart := ((mby-s.base)*c.ssY + sby) * s.outBlockH * c.stride
				colStart := (mbx*c.ssX + sbx) * s.outBlockW
				d.decodeBlock(c, rowStart+colStart)
			}
		}
	}
}

// Close returns the decoder to its pool. The reader must not be used after.
func (r *RowReader) Close() {
	if r.d == nil {
		return
	}

	r.d.reset()
	decoderPool.Put(r.d)
	r.d = nil
	r.img, r.out, r.tmp = nil, nil, nil
}
