package jpegn

import (
	"bytes"
	"embed"
	"fmt"
	"image"
	"image/color"
	"image/jpeg"
	"io"
	"math/rand/v2"
	"os"
	"path"
	"path/filepath"
	"strings"
	"testing"
)

//go:embed testdata/*.jpg
var fuzzCorpus embed.FS

// eachTier runs f once per instruction set the machine supports, so the narrow
// kernels are tested on a wide machine.
func eachTier(t *testing.T, f func(t *testing.T)) {
	t.Helper()

	tiers := simdTiers()
	if len(tiers) == 1 {
		f(t)

		return
	}

	for _, tier := range tiers {
		t.Run(tier, func(t *testing.T) {
			defer setTier(tiers[len(tiers)-1])
			setTier(tier)
			f(t)
		})
	}
}

// eachTierB benchmarks f once per instruction set the machine supports.
func eachTierB(b *testing.B, f func(b *testing.B)) {
	b.Helper()

	tiers := simdTiers()
	if len(tiers) == 1 {
		f(b)

		return
	}

	for _, tier := range tiers {
		b.Run(tier, func(b *testing.B) {
			defer setTier(tiers[len(tiers)-1])
			setTier(tier)
			f(b)
		})
	}
}

// addFuzzCorpus adds all embedded testdata/*.jpg files to the fuzzing seed corpus.
func addFuzzCorpus(f *testing.F) {
	f.Helper()

	files, err := fuzzCorpus.ReadDir("testdata")
	if err != nil {
		f.Fatalf("failed to read embedded dir: %v", err)
	}

	for _, file := range files {
		// embed.FS is always slash separated, so filepath.Join would build a
		// name with backslashes on Windows and never match.
		name := path.Join("testdata", file.Name())

		data, err := fuzzCorpus.ReadFile(name)
		if err != nil {
			f.Fatalf("failed to read embedded file %s: %v", name, err)
		}

		// Add the file content to the seed corpus.
		f.Add(data)
	}

	addConformanceCorpus(f)
}

// addConformanceCorpus seeds from the corpora named by CONFORMANCE_DIR, whose
// crash reproducers are far better fuzz seeds than the embedded testdata.
func addConformanceCorpus(f *testing.F) {
	f.Helper()

	env := os.Getenv("CONFORMANCE_DIR")
	if env == "" {
		return
	}

	for _, dir := range filepath.SplitList(env) {
		_ = filepath.Walk(dir, func(p string, fi os.FileInfo, err error) error {
			if err != nil || fi.IsDir() || fi.Size() > 1<<20 {
				return nil //nolint:nilerr
			}

			switch strings.ToLower(filepath.Ext(p)) {
			case ".jpg", ".jpeg":
				if data, err := os.ReadFile(p); err == nil {
					f.Add(data)
				}
			}

			return nil
		})
	}
}

// FuzzDecode tests the Decode function for panics with a variety of inputs.
func FuzzDecode(f *testing.F) {
	addFuzzCorpus(f)

	optsNN := &Options{ToRGBA: true, UpsampleMethod: NearestNeighbor}
	optsCR := &Options{ToRGBA: true, UpsampleMethod: CatmullRom}

	f.Fuzz(func(t *testing.T, data []byte) {
		// Test decoding to native format (e.g., YCbCr, Gray).
		_, _ = Decode(bytes.NewReader(data))

		// Test decoding to RGBA with Nearest Neighbor upsampling.
		_, _ = Decode(bytes.NewReader(data), optsNN)

		// Test decoding to RGBA with Catmull-Rom upsampling.
		_, _ = Decode(bytes.NewReader(data), optsCR)

		_, _ = DecodeExif(bytes.NewReader(data))

		if raw, err := RawExif(bytes.NewReader(data)); err == nil {
			_ = setExifOrientation(raw, 1)
		}
	})
}

// FuzzDecodeConfig tests the DecodeConfig function for panics.
// FuzzRowReader checks the rows a RowReader hands out against Decode.
func FuzzRowReader(f *testing.F) {
	addFuzzCorpus(f)

	f.Fuzz(func(t *testing.T, data []byte) {
		opts := &Options{ScaleDenom: 1 << (len(data) % 4)}
		if len(data)&4 != 0 {
			opts.UpsampleMethod = CatmullRom
		}

		want, wantErr := decodedRows(data, opts)
		got, _, err := readAllRows(data, opts, rand.New(rand.NewPCG(uint64(len(data)), 1)))
		if (err == nil) != (wantErr == nil) {
			t.Fatalf("RowReader error %v, Decode error %v", err, wantErr)
		}
		if err == nil && !bytes.Equal(got, want) {
			t.Fatalf("%d bytes of rows against %d from Decode", len(got), len(want))
		}
	})
}

func FuzzDecodeConfig(f *testing.F) {
	addFuzzCorpus(f)

	f.Fuzz(func(t *testing.T, data []byte) {
		_, _ = DecodeConfig(bytes.NewReader(data))
	})
}

// FuzzEncode checks every accepted image produces a decodable stream.
func FuzzEncode(f *testing.F) {
	f.Add(uint8(16), uint8(16), uint8(75), uint8(0), false, uint8(0), []byte{1, 2, 3, 4})
	f.Add(uint8(1), uint8(1), uint8(100), uint8(4), true, uint8(1), []byte{0})
	f.Add(uint8(37), uint8(9), uint8(1), uint8(3), true, uint8(3), []byte{255, 0, 128})

	f.Fuzz(func(t *testing.T, w, h, quality, sub uint8, optimize bool, rst uint8, pix []byte) {
		width := int(w)%97 + 1
		height := int(h)%97 + 1

		src := image.NewRGBA(image.Rect(0, 0, width, height))
		if len(pix) > 0 {
			for i := range src.Pix {
				src.Pix[i] = pix[i%len(pix)]
			}
		}

		for i := 3; i < len(src.Pix); i += 4 {
			src.Pix[i] = 0xFF
		}

		prog := sub/6&1 == 1
		adaptive := sub/12&1 == 1

		opts := &EncodeOptions{
			Quality:         int(quality)%101 + 1,
			Subsampling:     Subsampling(int(sub) % 6),
			OptimizeCoding:  optimize,
			Progressive:     prog,
			RestartInterval: int(rst),

			AdaptiveQuantization: adaptive,
		}

		var buf bytes.Buffer
		if err := Encode(&buf, src, opts); err != nil {
			t.Fatalf("Encode: %v", err)
		}

		data := buf.Bytes()

		got, err := Decode(bytes.NewReader(data))
		if err != nil {
			t.Fatalf("Decode: %v", err)
		}

		if got.Bounds().Dx() != width || got.Bounds().Dy() != height {
			t.Fatalf("bounds = %v, want %dx%d", got.Bounds(), width, height)
		}

		// The stdlib cannot read progressive restarts.
		if prog && rst > 0 {
			return
		}

		std, err := jpeg.Decode(bytes.NewReader(data))
		if err != nil {
			t.Fatalf("stdlib decode: %v", err)
		}

		if got.Bounds() != std.Bounds() {
			t.Fatalf("bounds = %v, want %v", got.Bounds(), std.Bounds())
		}
	})
}

// decodedRows is what Decode gives for data in the row format of a RowReader.
func decodedRows(data []byte, opts *Options) ([]byte, error) {
	cfg, err := DecodeConfig(bytes.NewReader(data))
	o := *opts
	o.ToRGBA = err == nil && cfg.ColorModel != color.GrayModel && cfg.ColorModel != color.CMYKModel

	img, err := Decode(bytes.NewReader(data), &o)
	if err != nil {
		return nil, err
	}

	var pix []byte
	var stride, bpp int
	switch m := img.(type) {
	case *image.Gray:
		pix, stride, bpp = m.Pix, m.Stride, 1
	case *image.RGBA:
		pix, stride, bpp = m.Pix, m.Stride, 4
	case *image.CMYK:
		pix, stride, bpp = m.Pix, m.Stride, 4
	default:
		return nil, fmt.Errorf("Decode returned %T", img)
	}

	b := img.Bounds()
	var out []byte
	for y := 0; y < b.Dy(); y++ {
		out = append(out, pix[y*stride:y*stride+b.Dx()*bpp]...)
	}

	return out, nil
}

// readAllRows reads every row of a RowReader, through Next and through
// ReadRows in chunks of random sizes.
func readAllRows(data []byte, opts *Options, rng *rand.Rand) ([]byte, bool, error) {
	r, err := NewRowReader(data, opts)
	if err != nil {
		return nil, false, err
	}
	defer r.Close()

	var out []byte
	for {
		var n int
		var err error
		if rng.IntN(2) == 0 {
			var band []byte
			band, n, err = r.Next()
			if len(band) != n*r.RowBytes() {
				return out, r.stream, fmt.Errorf("Next gave %d bytes for %d rows", len(band), n)
			}
			out = append(out, band...)
		} else {
			buf := make([]byte, r.RowBytes()*(1+rng.IntN(40)))
			n, err = r.ReadRows(buf)
			out = append(out, buf[:n*r.RowBytes()]...)
		}
		if err == io.EOF {
			return out, r.stream, nil
		}
		if err != nil {
			return out, r.stream, err
		}
	}
}

// TestRowReader checks the rows a RowReader hands out against Decode, for the
// embedded files and for encoded ones of every subsampling, with restarts,
// every scale and both upsampling methods, whole and damaged.
func TestRowReader(t *testing.T) {
	rng := rand.New(rand.NewPCG(5, 9))
	check := func(name string, data []byte, opts *Options) bool {
		t.Helper()
		want, wantErr := decodedRows(data, opts)
		got, stream, err := readAllRows(data, opts, rng)
		if (err == nil) != (wantErr == nil) {
			t.Fatalf("%s %+v: RowReader error %v, Decode error %v", name, *opts, err, wantErr)
		}
		if err == nil && !bytes.Equal(got, want) {
			at := 0
			for at < len(got) && at < len(want) && got[at] == want[at] {
				at++
			}
			t.Fatalf("%s %+v (stream %v): %d bytes against %d, first difference at byte %d", name, *opts, stream, len(got), len(want), at)
		}

		return stream
	}
	options := func() *Options {
		return &Options{ScaleDenom: []int{1, 2, 4, 8}[rng.IntN(4)], UpsampleMethod: UpsampleMethod(rng.IntN(2))}
	}

	entries, err := fuzzCorpus.ReadDir("testdata")
	if err != nil {
		t.Fatal(err)
	}
	for _, e := range entries {
		data, err := fuzzCorpus.ReadFile(path.Join("testdata", e.Name()))
		if err != nil {
			t.Fatal(err)
		}
		for _, scale := range []int{1, 2, 4, 8} {
			for _, m := range []UpsampleMethod{NearestNeighbor, CatmullRom} {
				check(e.Name(), data, &Options{ScaleDenom: scale, UpsampleMethod: m})
			}
		}
	}

	streamed := 0
	for i := range 300 {
		w, h := 1+rng.IntN(260), 1+rng.IntN(260)
		img := image.NewRGBA(image.Rect(0, 0, w, h))
		for k := range img.Pix {
			img.Pix[k] = byte(rng.IntN(256))
		}
		for y := 0; y < h; y++ {
			for x := 0; x < w; x++ {
				o := img.PixOffset(x, y)
				img.Pix[o] = byte(x * 255 / w)
				img.Pix[o+3] = 255
			}
		}
		var b bytes.Buffer
		eo := &EncodeOptions{
			Quality:     10 + rng.IntN(90),
			Subsampling: Subsampling(1 + rng.IntN(5)),
		}
		if rng.IntN(3) == 0 {
			eo.RestartInterval = 1 + rng.IntN(20)
		}
		if err := Encode(&b, img, eo); err != nil {
			t.Fatal(err)
		}
		data := b.Bytes()
		switch rng.IntN(4) {
		case 0:
			data = data[:len(data)/2+rng.IntN(len(data)/2)]
		case 1:
			data = append([]byte(nil), data...)
			for range 1 + rng.IntN(4) {
				k := len(data)/4 + rng.IntN(len(data)*3/4)
				data[k] ^= byte(1 + rng.IntN(255))
			}
		}
		if check(fmt.Sprintf("image %d (%dx%d)", i, w, h), data, options()) {
			streamed++
		}
	}
	if streamed < 150 {
		t.Errorf("only %d of 300 encoded images were streamed", streamed)
	}
}
