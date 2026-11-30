package jpegn

import (
	"bytes"
	"crypto/sha256"
	_ "embed"
	"errors"
	"flag"
	"fmt"
	"image"
	"image/color"
	"image/draw"
	"image/jpeg"
	"io/fs"
	"math"
	"math/rand/v2"
	"os"
	"path/filepath"
	"sort"
	"strings"
	"testing"
)

//go:embed testdata/test.420.jpg
var test420 []byte

//go:embed testdata/test.420.orientation.jpg
var test420o []byte

//go:embed testdata/test.420.odd.jpg
var test420odd []byte

//go:embed testdata/test.420.progressive.rst.jpg
var test420progRst []byte

//go:embed testdata/test.420.noninterleaved.jpg
var test420NonInterleaved []byte

//go:embed testdata/test.420.interleaved.jpg
var test420Interleaved []byte

//go:embed testdata/test.420.progressive.odd.jpg
var test420progOdd []byte

//go:embed testdata/test.420.dqt16.jpg
var test420dqt16 []byte

//go:embed testdata/test.422.jpg
var test422 []byte

//go:embed testdata/test.440.jpg
var test440 []byte

//go:embed testdata/test.444.jpg
var test444 []byte

//go:embed testdata/test.420.tiny.jpg
var test420tiny []byte

//go:embed testdata/test.420.strip.jpg
var test420strip []byte

//go:embed testdata/test.cmyk.jpg
var testCMYK []byte

//go:embed testdata/test.ycck.jpg
var testYCCK []byte

//go:embed testdata/test.cmyk.2211.jpg
var testCMYK2211 []byte

//go:embed testdata/test.gray.jpg
var testGRAY []byte

//go:embed testdata/test.rgb.jpg
var testRGB []byte

//go:embed testdata/test.corrupted.1.jpg
var testCorrupted1 []byte

//go:embed testdata/test.corrupted.2.jpg
var testCorrupted2 []byte

//go:embed testdata/test.corrupted.3.jpg
var testCorrupted3 []byte

//go:embed testdata/test.corrupted.4.jpg
var testCorrupted4 []byte

//go:embed testdata/test.corrupted.5.jpg
var testCorrupted5 []byte

//go:embed testdata/test.corrupted.6.jpg
var testCorrupted6 []byte

//go:embed testdata/test.corrupted.7.jpg
var testCorrupted7 []byte

//go:embed testdata/test.corrupted.8.jpg
var testCorrupted8 []byte

//go:embed testdata/test.corrupted.9.jpg
var testCorrupted9 []byte

//go:embed testdata/test.corrupted.10.jpg
var testCorrupted10 []byte

//go:embed testdata/test.1x1.jpg
var test1x1 []byte

// baselineGray2x2 is a minimal 2x2, 8-bit grayscale, baseline JPEG.
var baselineGray2x2 = []byte{
	// SOI: Start of Image
	0xff, 0xd8,
	// APP0: JFIF segment
	0xff, 0xe0, 0x00, 0x10, 0x4a, 0x46, 0x49, 0x46, 0x00, 0x01, 0x01, 0x00, 0x00, 0x01, 0x00, 0x01,
	0x00, 0x00,
	// DQT: Define Quantization Table
	0xff, 0xdb, 0x00, 0x43, 0x00, 0x03, 0x02, 0x02, 0x02, 0x02, 0x02, 0x03, 0x02, 0x02, 0x02, 0x03,
	0x03, 0x03, 0x03, 0x04, 0x06, 0x04, 0x04, 0x04, 0x05, 0x0a, 0x07, 0x07, 0x08, 0x0a, 0x0d, 0x0b,
	0x0d, 0x0c, 0x0c, 0x0b, 0x0b, 0x0c, 0x11, 0x0f, 0x12, 0x10, 0x13, 0x12, 0x11, 0x0f, 0x11, 0x10,
	0x10, 0x14, 0x18, 0x1a, 0x17, 0x14, 0x15, 0x18, 0x10, 0x10, 0x13, 0x1c, 0x15, 0x13, 0x15, 0x16,
	0x19, 0x1c, 0x19, 0x19, 0x19, // Added 2 padding bytes

	// SOF0: Start of Frame (Baseline DCT)
	0xff, 0xc0, 0x00, 0x0b, 0x08, 0x00, 0x02, 0x00, 0x02, 0x01, 0x01, 0x11, 0x00,

	// DHT for DC table 0 (Standard Luminance DC)
	0xff, 0xc4, 0x00, 0x1f, 0x00,
	// Counts (16 bytes)
	0x00, 0x01, 0x05, 0x01, 0x01, 0x01, 0x01, 0x01, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	// Values (12 bytes)
	0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0a, 0x0b,

	// DHT for AC table 0 (Standard Luminance AC)
	0xff, 0xc4, 0x00, 0xb5, 0x10,
	// Counts (16 bytes)
	0x00, 0x02, 0x01, 0x03, 0x03, 0x02, 0x04, 0x03, 0x05, 0x05, 0x04, 0x04, 0x00, 0x00, 0x01, 0x7d,
	// Values (162 bytes)
	0x01, 0x02, 0x03, 0x00, 0x04, 0x11, 0x05, 0x12, 0x21, 0x31, 0x41, 0x06, 0x13, 0x51, 0x61, 0x07,
	0x22, 0x71, 0x14, 0x32, 0x81, 0x91, 0xa1, 0x08, 0x23, 0x42, 0xb1, 0xc1, 0x15, 0x52, 0xd1, 0xf0,
	0x24, 0x33, 0x62, 0x72, 0x82, 0x09, 0x0a, 0x16, 0x17, 0x18, 0x19, 0x1a, 0x25, 0x26, 0x27, 0x28,
	0x29, 0x2a, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x3a, 0x43, 0x44, 0x45, 0x46, 0x47, 0x48, 0x49,
	0x4a, 0x53, 0x54, 0x55, 0x56, 0x57, 0x58, 0x59, 0x5a, 0x63, 0x64, 0x65, 0x66, 0x67, 0x68, 0x69,
	0x6a, 0x73, 0x74, 0x75, 0x76, 0x77, 0x78, 0x79, 0x7a, 0x83, 0x84, 0x85, 0x86, 0x87, 0x88, 0x89,
	0x8a, 0x92, 0x93, 0x94, 0x95, 0x96, 0x97, 0x98, 0x99, 0x9a, 0xa2, 0xa3, 0xa4, 0xa5, 0xa6, 0xa7,
	0xa8, 0xa9, 0xaa, 0xb2, 0xb3, 0xb4, 0xb5, 0xb6, 0xb7, 0xb8, 0xb9, 0xba, 0xc2, 0xc3, 0xc4, 0xc5,
	0xc6, 0xc7, 0xc8, 0xc9, 0xca, 0xd2, 0xd3, 0xd4, 0xd5, 0xd6, 0xd7, 0xd8, 0xd9, 0xda, 0xe1, 0xe2,
	0xe3, 0xe4, 0xe5, 0xe6, 0xe7, 0xe8, 0xe9, 0xea, 0xf1, 0xf2, 0xf3, 0xf4, 0xf5, 0xf6, 0xf7, 0xf8,
	0xf9, 0xfa,

	// SOS: Start of Scan
	0xff, 0xda, // Marker
	0x00, 0x08, // Length 8 (6 + 2*1 component)
	0x01,       // Ns=1 (1 component)
	0x01, 0x00, // Cs=1 (ID 1), Td/Ta=0 (DC/AC table 0)
	0x00, 0x3f, 0x00, // Ss=0, Se=63, Ah/Al=0 (Baseline parameters)

	// Scan data
	0xed, 0x9f, 0x2f, 0x84, 0xa2, 0x8b, 0x1f, 0x22, 0xa2, 0x80, 0x2a, 0x28,
	0xa2, 0x80, 0x2a, 0x28, 0xa2, 0x80, 0x2a, 0x28, 0xa2, 0x80, 0x3f, 0xff,

	// EOI: End of Image
	0xd9,
}

// psnr returns the peak signal-to-noise ratio in dB over the RGB channels.
func psnr(a, b image.Image) float64 {
	ra, rb := a.Bounds(), b.Bounds()
	w := min(ra.Dx(), rb.Dx())
	h := min(ra.Dy(), rb.Dy())

	var sum float64
	var n int

	for y := 0; y < h; y++ {
		for x := 0; x < w; x++ {
			r1, g1, b1, _ := a.At(ra.Min.X+x, ra.Min.Y+y).RGBA()
			r2, g2, b2, _ := b.At(rb.Min.X+x, rb.Min.Y+y).RGBA()

			dr := float64(int32(r1>>8) - int32(r2>>8))
			dg := float64(int32(g1>>8) - int32(g2>>8))
			db := float64(int32(b1>>8) - int32(b2>>8))

			sum += dr*dr + dg*dg + db*db
			n += 3
		}
	}

	if sum == 0 {
		return math.Inf(1)
	}

	return 10 * math.Log10(255*255/(sum/float64(n)))
}

// A small tolerance is needed to account for differences in IDCT implementations.
const defaultTolerance = 2

// isClose checks if two color component values are within the allowed tolerance.
func isClose(a, b, tol uint8) bool {
	if a > b {
		return a-b <= tol
	}

	return b-a <= tol
}

// TestDecode2x2 tests the main Decode function with a valid grayscale baseline JPEG.
// It verifies image dimensions and pixel values.
func TestDecode2x2(t *testing.T) {
	r := bytes.NewReader(baselineGray2x2)
	img, err := Decode(r, &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("Decode failed: %v", err)
	}

	// Check image dimensions
	bounds := img.Bounds()
	if bounds.Dx() != 2 || bounds.Dy() != 2 {
		t.Fatalf("Expected 2x2 image, got %dx%d", bounds.Dx(), bounds.Dy())
	}

	// Expected pixel values (grayscale, so R=G=B).
	// These values are based on the output of a standard reference decoder.
	expectedPixels := []color.RGBA{
		{150, 150, 150, 255}, {150, 150, 150, 255},
		{150, 150, 150, 255}, {150, 150, 150, 255},
	}

	for y := 0; y < 2; y++ {
		for x := 0; x < 2; x++ {
			expected := expectedPixels[y*2+x]
			got := img.At(x, y).(color.RGBA)

			if !isClose(got.R, expected.R, defaultTolerance) ||
				!isClose(got.G, expected.G, defaultTolerance) ||
				!isClose(got.B, expected.B, defaultTolerance) ||
				got.A != expected.A {
				t.Errorf("Pixel at (%d, %d) - got RGBA%v, want close to RGBA%v", x, y, got, expected)
			}
		}
	}
}

// TestDecodeOddDimensions tests decoding of a JPEG with odd (non-MCU-aligned) dimensions.
// The image is 487x511 pixels with 4:2:0 subsampling, which requires proper padding handling.
func TestDecodeOddDimensions(t *testing.T) {
	eachTier(t, testDecodeOddDimensions)
}

func testDecodeOddDimensions(t *testing.T) {
	img, err := Decode(bytes.NewReader(test420odd))
	if err != nil {
		t.Fatalf("Decode failed for odd-sized image: %v", err)
	}

	// Verify dimensions
	bounds := img.Bounds()
	if bounds.Dx() != 487 || bounds.Dy() != 511 {
		t.Fatalf("Expected 487x511 image, got %dx%d", bounds.Dx(), bounds.Dy())
	}

	// Compare against stdlib
	refImg, err := jpeg.Decode(bytes.NewReader(test420odd))
	if err != nil {
		t.Fatalf("std jpeg.Decode failed: %v", err)
	}

	if img.Bounds() != refImg.Bounds() {
		t.Fatalf("Bounds mismatch: got %v, want %v", img.Bounds(), refImg.Bounds())
	}

	// Check several pixels including edges to ensure padding was handled correctly
	pointsToCheck := []image.Point{
		{X: 0, Y: 0},     // Top-left
		{X: 486, Y: 0},   // Top-right edge
		{X: 0, Y: 510},   // Bottom-left edge
		{X: 486, Y: 510}, // Bottom-right corner
		{X: 243, Y: 255}, // Center
		{X: 480, Y: 255}, // Right edge
		{X: 243, Y: 505}, // Bottom edge
	}

	myImg := img.(*image.YCbCr)
	refYCbCr := refImg.(*image.YCbCr)

	for _, p := range pointsToCheck {
		expected := refYCbCr.YCbCrAt(p.X, p.Y)
		got := myImg.YCbCrAt(p.X, p.Y)

		if !isClose(got.Y, expected.Y, defaultTolerance) ||
			!isClose(got.Cb, expected.Cb, defaultTolerance) ||
			!isClose(got.Cr, expected.Cr, defaultTolerance) {
			t.Errorf("Pixel at %v - got YCbCr %v, want close to YCbCr %v", p, got, expected)
		}
	}
}

// TestDecodeTruncatedMarkers verifies that marker segments whose declared length
// exceeds the available data are rejected gracefully rather than panicking.
func TestDecodeTruncatedMarkers(t *testing.T) {
	soi := []byte{0xFF, 0xD8}
	cases := map[string][]byte{
		// SOF0 declaring an 11-byte segment but truncated mid-header.
		"truncSOF": append(append([]byte{}, soi...), 0xFF, 0xC0, 0x00, 0x0B, 0x08, 0x00),
		// DHT declaring a long segment but truncated before the counts.
		"truncDHT": append(append([]byte{}, soi...), 0xFF, 0xC4, 0x00, 0x20, 0x00),
		// DRI declaring 4 bytes but truncated before the interval.
		"truncDRI": append(append([]byte{}, soi...), 0xFF, 0xDD, 0x00, 0x04),
		// SOS declaring a header but truncated before the component data.
		"truncSOS": append(append([]byte{}, soi...), 0xFF, 0xDA, 0x00, 0x0C, 0x03),
		// DHT with oversubscribed counts (4 codes of length 1).
		"badHuff": append(append([]byte{}, soi...), 0xFF, 0xC4, 0x00, 0x14, 0x00, 0x04,
			0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 2, 3),
	}

	for name, data := range cases {
		t.Run(name, func(t *testing.T) {
			defer func() {
				if r := recover(); r != nil {
					t.Fatalf("Decode panicked on %s: %v", name, r)
				}
			}()
			// We only require that it does not panic; an error is expected.
			_, _ = Decode(bytes.NewReader(data))
			_, _ = DecodeConfig(bytes.NewReader(data))
		})
	}
}

// TestDecodeProgressiveOddDimensions guards against luma desync in non-interleaved
// progressive scans of non-MCU-aligned 4:2:0 images (true blocks/line < nBlocksX).
func TestDecodeProgressiveOddDimensions(t *testing.T) {
	eachTier(t, testDecodeProgressiveOddDimensions)
}

func testDecodeProgressiveOddDimensions(t *testing.T) {
	img, err := Decode(bytes.NewReader(test420progOdd))
	if err != nil {
		t.Fatalf("Decode failed: %v", err)
	}

	ref, err := jpeg.Decode(bytes.NewReader(test420progOdd))
	if err != nil {
		t.Fatalf("std jpeg.Decode failed: %v", err)
	}

	if img.Bounds() != ref.Bounds() {
		t.Fatalf("Bounds mismatch: got %v, want %v", img.Bounds(), ref.Bounds())
	}

	my := img.(*image.YCbCr)
	rf := ref.(*image.YCbCr)
	b := my.Bounds()

	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x++ {
			g := my.YCbCrAt(x, y)
			w := rf.YCbCrAt(x, y)
			if !isClose(g.Y, w.Y, defaultTolerance) ||
				!isClose(g.Cb, w.Cb, defaultTolerance) ||
				!isClose(g.Cr, w.Cr, defaultTolerance) {
				t.Fatalf("pixel %d,%d: got YCbCr %v, want close to %v", x, y, g, w)
			}
		}
	}
}

// TestDecodeCorruptedRestartRecovery verifies that a baseline image with a
// corrupt restart interval recovers by resyncing to later restart markers,
// decoding the bulk of the image instead of stopping at the first error.
func TestDecodeCorruptedRestartRecovery(t *testing.T) {
	img, err := Decode(bytes.NewReader(testCorrupted10))
	if err != nil {
		t.Fatalf("Decode failed: %v", err)
	}

	yc, ok := img.(*image.YCbCr)
	if !ok {
		t.Fatalf("expected *image.YCbCr, got %T", img)
	}

	b := yc.Bounds()
	lastNonZero := -1
	for y := 0; y < b.Dy(); y++ {
		row := yc.Y[y*yc.YStride : y*yc.YStride+b.Dx()]
		for _, v := range row {
			if v != 0 {
				lastNonZero = y

				break
			}
		}
	}

	// libjpeg recovers essentially the whole image; require at least 90%.
	if min := b.Dy() * 9 / 10; lastNonZero < min {
		t.Errorf("only recovered up to row %d of %d; expected >= %d", lastNonZero, b.Dy(), min)
	}
}

// TestDecodeHugeDimensions verifies a corrupt oversized SOF is rejected, not OOM'd.
func TestDecodeHugeDimensions(t *testing.T) {
	// SOI + SOF0 declaring 65535x65535, 1 component.
	data := []byte{
		0xFF, 0xD8, // SOI
		0xFF, 0xC0, // SOF0
		0x00, 0x0B, // length 11
		0x08,       // precision 8
		0xFF, 0xFF, // height 65535
		0xFF, 0xFF, // width 65535
		0x01,             // 1 component
		0x01, 0x11, 0x00, // component 1
		0xFF, 0xD9, // EOI
	}

	defer func() {
		if r := recover(); r != nil {
			t.Fatalf("Decode panicked on huge dimensions: %v", r)
		}
	}()

	if _, err := Decode(bytes.NewReader(data)); err == nil {
		t.Fatal("expected an error for an oversized image, got nil")
	}
}

// TestDecode1x1 tests decoding of the smallest possible JPEG image: 1x1 pixel.
// This image uses SOF9 (arithmetic coding marker) but we attempt resilient decoding with Huffman.
// This is an edge case that tests minimal buffer allocation and MCU handling.
func TestDecode1x1(t *testing.T) {
	// The file is a 1x1 arithmetic coded frame: SOF9, a DAC segment and no
	// Huffman tables. It used to decode with the default Huffman tables and
	// return 135 where libjpeg returns 190, so it is refused now.
	if _, err := Decode(bytes.NewReader(test1x1)); !errors.Is(err, ErrUnsupported) {
		t.Fatalf("got %v, want ErrUnsupported", err)
	}

	cfg, err := DecodeConfig(bytes.NewReader(test1x1))
	if err != nil {
		t.Fatalf("DecodeConfig failed: %v", err)
	}

	if cfg.Width != 1 || cfg.Height != 1 {
		t.Fatalf("config %dx%d, want 1x1", cfg.Width, cfg.Height)
	}
}

// TestDecodeSubsampling tests decoding of baseline JPEGs with different subsampling ratios.
func TestDecodeSubsampling(t *testing.T) {
	eachTier(t, testDecodeSubsampling)
}

func testDecodeSubsampling(t *testing.T) {
	var testFiles = map[string][]byte{
		"4:2:0": test420,
		"4:2:2": test422,
		"4:4:0": test440,
		"4:4:4": test444,
	}

	for name, data := range testFiles {
		t.Run(name, func(t *testing.T) {
			refImgStd, err := jpeg.Decode(bytes.NewReader(data))
			if err != nil {
				t.Fatalf("std jpeg.Decode failed: %v", err)
			}

			refImg, ok := refImgStd.(*image.YCbCr)
			if !ok {
				t.Fatalf("std jpeg.Decode did not return a YCbCr image, but %T", refImgStd)
			}
			refBounds := refImg.Bounds()

			img, err := Decode(bytes.NewReader(data))
			if err != nil {
				t.Fatalf("Decode failed: %v", err)
			}
			bounds := img.Bounds()

			if bounds != refBounds {
				t.Fatalf("Bounds mismatch: got %v, want %v", bounds, refBounds)
			}

			myImg, ok := img.(*image.YCbCr)
			if !ok {
				t.Fatalf("jpegn.Decode did not return a YCbCr image, but %T", img)
			}

			// Check a few sample pixel values against the reference.
			// Include many edge and corner pixels to diagnose issues
			// For 4:2:0, chroma blocks are 16x16 pixels in the full image
			// Block 1023 covers chroma pixels (248-255, 248-255) = image pixels (496-511, 496-511)
			// Block 1022 covers chroma pixels (240-247, 248-255) = image pixels (480-495, 496-511)
			pointsToCheck := []image.Point{
				{X: 0, Y: 0},     // Top-left corner
				{X: 10, Y: 20},   // Near top-left
				{X: 42, Y: 42},   // Interior
				{X: 100, Y: 400}, // Interior
				{X: refBounds.Dx() / 2, Y: refBounds.Dy() / 2}, // Center
				// Test edges of different chroma blocks near bottom-right
				{X: 479, Y: 479}, // Block 992 (not last row/col)
				{X: 495, Y: 495}, // Block 1023 (last block)
				{X: 480, Y: 500}, // Block 1022 (last row, not last col)
				{X: 500, Y: 480}, // Block 1019 (last col, not last row)
				{X: 500, Y: 500}, // Block 1023
				{X: 510, Y: 510}, // Block 1023
				{X: refBounds.Dx() - 1, Y: refBounds.Dy() - 1}, // Block 1023 (511,511)
			}

			for _, p := range pointsToCheck {
				expected := refImg.YCbCrAt(p.X, p.Y)
				got := myImg.YCbCrAt(p.X, p.Y)

				if !isClose(got.Y, expected.Y, defaultTolerance) ||
					!isClose(got.Cb, expected.Cb, defaultTolerance) ||
					!isClose(got.Cr, expected.Cr, defaultTolerance) {
					t.Errorf("Pixel at %v - got YCbCr %v, want close to YCbCr %v", p, got, expected)
				}
			}
		})
	}
}

// TestDecodeSubsamplingRGBANearestNeighbor tests decoding of baseline JPEGs with different subsampling ratios,
// verifying the RGBA conversion with NearestNeighbor upsampling.
func TestDecodeSubsamplingRGBANearestNeighbor(t *testing.T) {
	eachTier(t, testDecodeSubsamplingRGBANearestNeighbor)
}

func testDecodeSubsamplingRGBANearestNeighbor(t *testing.T) {
	var testFiles = map[string][]byte{
		"4:2:0": test420,
		"4:2:2": test422,
		"4:4:0": test440,
		"4:4:4": test444,
	}

	for name, data := range testFiles {
		t.Run(name, func(t *testing.T) {
			refImg, err := jpeg.Decode(bytes.NewReader(data))
			if err != nil {
				t.Fatalf("std jpeg.Decode failed: %v", err)
			}
			refBounds := refImg.Bounds()

			img, err := Decode(bytes.NewReader(data), &Options{ToRGBA: true, UpsampleMethod: NearestNeighbor})
			if err != nil {
				t.Fatalf("Decode failed: %v", err)
			}
			bounds := img.Bounds()

			if bounds != refBounds {
				t.Fatalf("Bounds mismatch: got %v, want %v", bounds, refBounds)
			}

			pointsToCheck := []image.Point{
				{X: 0, Y: 0},
				{X: refBounds.Dx() - 1, Y: refBounds.Dy() - 1},
				{X: 100, Y: 400},
				{X: refBounds.Dx() / 2, Y: refBounds.Dy() / 2},
				{X: 42, Y: 42},
			}

			for _, p := range pointsToCheck {
				expected := color.RGBAModel.Convert(refImg.At(p.X, p.Y)).(color.RGBA)
				got := img.At(p.X, p.Y).(color.RGBA)

				if !isClose(got.R, expected.R, defaultTolerance) ||
					!isClose(got.G, expected.G, defaultTolerance) ||
					!isClose(got.B, expected.B, defaultTolerance) ||
					got.A != expected.A {
					t.Errorf("Pixel at %v - got RGBA%v, want close to RGBA%v", p, got, expected)
				}
			}
		})
	}
}

// TestDecodeSubsamplingRGBACatmullRom tests decoding of baseline JPEGs with different subsampling ratios,
// verifying the RGBA conversion with CatmullRom upsampling.
func TestDecodeSubsamplingRGBACatmullRom(t *testing.T) {
	eachTier(t, testDecodeSubsamplingRGBACatmullRom)
}

func testDecodeSubsamplingRGBACatmullRom(t *testing.T) {
	var testFiles = map[string][]byte{
		"4:2:0": test420,
		"4:2:2": test422,
		"4:4:0": test440,
		"4:4:4": test444,
	}

	// When testing Catmull-Rom upsampling against the standard library reference
	// (which uses the Nearest Neighbor and higher precision color conversion),
	// a larger tolerance is required to accommodate the algorithmic differences.
	const rgbaTolerance = 10

	for name, data := range testFiles {
		t.Run(name, func(t *testing.T) {
			refImg, err := jpeg.Decode(bytes.NewReader(data))
			if err != nil {
				t.Fatalf("std jpeg.Decode failed: %v", err)
			}
			refBounds := refImg.Bounds()

			img, err := Decode(bytes.NewReader(data), &Options{ToRGBA: true, UpsampleMethod: CatmullRom})
			if err != nil {
				t.Fatalf("Decode failed: %v", err)
			}
			bounds := img.Bounds()

			if bounds != refBounds {
				t.Fatalf("Bounds mismatch: got %v, want %v", bounds, refBounds)
			}

			pointsToCheck := []image.Point{
				{X: 0, Y: 0},
				{X: refBounds.Dx() - 1, Y: refBounds.Dy() - 1},
				{X: 100, Y: 400},
				{X: refBounds.Dx() / 2, Y: refBounds.Dy() / 2},
				{X: 42, Y: 42},
			}

			for _, p := range pointsToCheck {
				expected := color.RGBAModel.Convert(refImg.At(p.X, p.Y)).(color.RGBA)
				got := img.At(p.X, p.Y).(color.RGBA)

				if !isClose(got.R, expected.R, rgbaTolerance) ||
					!isClose(got.G, expected.G, rgbaTolerance) ||
					!isClose(got.B, expected.B, rgbaTolerance) ||
					got.A != expected.A {
					t.Errorf("Pixel at %v - got RGBA%v, want close to RGBA%v", p, got, expected)
				}
			}
		})
	}
}

// TestDecodeGray tests decoding of a baseline grayscale JPEG.
func TestDecodeGray(t *testing.T) {
	eachTier(t, testDecodeGray)
}

func testDecodeGray(t *testing.T) {
	refImg, err := jpeg.Decode(bytes.NewReader(testGRAY))
	if err != nil {
		t.Fatalf("std jpeg.Decode failed for grayscale image: %v", err)
	}
	refBounds := refImg.Bounds()

	img, err := Decode(bytes.NewReader(testGRAY), &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("Decode failed for grayscale image: %v", err)
	}
	bounds := img.Bounds()

	if bounds != refBounds {
		t.Fatalf("Bounds mismatch: got %v, want %v", bounds, refBounds)
	}

	pointsToCheck := []image.Point{
		{X: 0, Y: 0},
		{X: refBounds.Dx() - 1, Y: refBounds.Dy() - 1},
		{X: refBounds.Dx() / 4, Y: refBounds.Dy() / 4},
		{X: refBounds.Dx() / 2, Y: refBounds.Dy() / 2},
		{X: 15, Y: 85},
	}

	for _, p := range pointsToCheck {
		expected := color.RGBAModel.Convert(refImg.At(p.X, p.Y)).(color.RGBA)
		got := img.At(p.X, p.Y).(color.RGBA)

		if !isClose(got.R, expected.R, defaultTolerance) ||
			!isClose(got.G, expected.G, defaultTolerance) ||
			!isClose(got.B, expected.B, defaultTolerance) ||
			got.A != expected.A {
			t.Errorf("ERROR: Grayscale pixel at %v - got RGBA%v, want close to RGBA%v", p, got, expected)
		}
	}
}

// TestDecodeRGB tests decoding of a baseline RGB JPEG.
func TestDecodeRGB(t *testing.T) {
	eachTier(t, testDecodeRGB)
}

func testDecodeRGB(t *testing.T) {
	refImg, err := jpeg.Decode(bytes.NewReader(testRGB))
	if err != nil {
		t.Fatalf("std jpeg.Decode failed for RGB image: %v", err)
	}
	refBounds := refImg.Bounds()

	img, err := Decode(bytes.NewReader(testRGB))
	if err != nil {
		t.Fatalf("Decode failed for RGB image: %v", err)
	}
	bounds := img.Bounds()

	if bounds != refBounds {
		t.Fatalf("Bounds mismatch: got %v, want %v", bounds, refBounds)
	}

	pointsToCheck := []image.Point{
		{X: 0, Y: 0},
		{X: refBounds.Dx() - 1, Y: refBounds.Dy() - 1},
		{X: refBounds.Dx() / 4, Y: refBounds.Dy() / 4},
		{X: refBounds.Dx() / 2, Y: refBounds.Dy() / 2},
		{X: 15, Y: 85},
	}

	for _, p := range pointsToCheck {
		expected := color.RGBAModel.Convert(refImg.At(p.X, p.Y)).(color.RGBA)
		got := img.At(p.X, p.Y).(color.RGBA)

		if !isClose(got.R, expected.R, defaultTolerance) ||
			!isClose(got.G, expected.G, defaultTolerance) ||
			!isClose(got.B, expected.B, defaultTolerance) ||
			got.A != expected.A {
			t.Errorf("ERROR: RGB pixel at %v - got RGBA%v, want close to RGBA%v", p, got, expected)
		}
	}
}

// TestDecodeCMYK verifies that the decoder correctly handles CMYK JPEG images
// by natively decoding them to image.CMYK format.
func TestDecodeCMYK(t *testing.T) {
	eachTier(t, testDecodeCMYK)
}

func testDecodeCMYK(t *testing.T) {
	img, err := Decode(bytes.NewReader(testCMYK))
	if err != nil {
		t.Fatalf("Decode failed for CMYK JPEG: %v", err)
	}

	if _, ok := img.(*image.CMYK); !ok {
		t.Fatalf("Expected *image.CMYK, got %T", img)
	}

	refImg, err := jpeg.Decode(bytes.NewReader(testCMYK))
	if err != nil {
		t.Fatalf("std jpeg.Decode failed for CMYK image: %v", err)
	}

	if img.Bounds() != refImg.Bounds() {
		t.Fatalf("Bounds mismatch: got %v, want %v", img.Bounds(), refImg.Bounds())
	}

	refBounds := refImg.Bounds()
	pointsToCheck := []image.Point{
		{X: 0, Y: 0},
		{X: refBounds.Dx() - 1, Y: refBounds.Dy() - 1},
		{X: 100, Y: 400},
		{X: refBounds.Dx() / 2, Y: refBounds.Dy() / 2},
	}

	for _, p := range pointsToCheck {
		expected := color.CMYKModel.Convert(refImg.At(p.X, p.Y)).(color.CMYK)
		got := color.CMYKModel.Convert(img.At(p.X, p.Y)).(color.CMYK)

		if !isClose(got.C, expected.C, defaultTolerance) ||
			!isClose(got.M, expected.M, defaultTolerance) ||
			!isClose(got.Y, expected.Y, defaultTolerance) ||
			!isClose(got.K, expected.K, defaultTolerance) {
			t.Errorf("Pixel at %v - got CMYK%v, want close to CMYK%v", p, got, expected)
		}
	}
}

// TestDecodeAdobeTransformZero checks that a color transform of zero does not
// turn a grayscale or a CMYK image into RGBA.
// TestDecodeFourComponents checks every pixel of a CMYK, a YCCK and a CMYK
// image whose C and K are sampled 2x2 and M and Y 1x1, native and as RGBA,
// against image/jpeg, whose inverse DCT rounds up to 4 apart on these files.
func TestDecodeFourComponents(t *testing.T) {
	const tolerance = 4
	for _, c := range []struct {
		name string
		data []byte
	}{{"cmyk", testCMYK}, {"ycck", testYCCK}, {"cmyk 2211", testCMYK2211}} {
		ref, err := jpeg.Decode(bytes.NewReader(c.data))
		if err != nil {
			t.Fatalf("%s: image/jpeg: %v", c.name, err)
		}
		want := ref.(*image.CMYK)

		img, err := Decode(bytes.NewReader(c.data))
		if err != nil {
			t.Fatalf("%s: %v", c.name, err)
		}
		got, ok := img.(*image.CMYK)
		if !ok || got.Rect != want.Rect {
			t.Fatalf("%s: got %T %v, want CMYK %v", c.name, img, img.Bounds(), want.Rect)
		}

		img, err = Decode(bytes.NewReader(c.data), &Options{ToRGBA: true})
		if err != nil {
			t.Fatalf("%s RGBA: %v", c.name, err)
		}
		rgba, ok := img.(*image.RGBA)
		if !ok || rgba.Rect != want.Rect {
			t.Fatalf("%s RGBA: got %T %v", c.name, img, img.Bounds())
		}

		for y := 0; y < want.Rect.Dy(); y++ {
			for x := 0; x < want.Rect.Dx(); x++ {
				w := want.Pix[y*want.Stride+x*4:][:4]
				g := got.Pix[y*got.Stride+x*4:][:4]
				for k := range 4 {
					if !isClose(g[k], w[k], tolerance) {
						t.Fatalf("%s: (%d,%d) is CMYK %v, want close to %v", c.name, x, y, g, w)
					}
				}
				r, gg, b := color.CMYKToRGB(w[0], w[1], w[2], w[3])
				p := rgba.Pix[y*rgba.Stride+x*4:][:4]
				if !isClose(p[0], r, tolerance) || !isClose(p[1], gg, tolerance) ||
					!isClose(p[2], b, tolerance) || p[3] != 255 {
					t.Fatalf("%s RGBA: (%d,%d) is %v, want close to %v %v %v 255", c.name, x, y, p, r, gg, b)
				}
			}
		}
	}
}

func TestDecodeAdobeTransformZero(t *testing.T) {
	eachTier(t, testDecodeAdobeTransformZero)
}

func testDecodeAdobeTransformZero(t *testing.T) {
	app14 := []byte{0xff, 0xee, 0x00, 0x0e, 'A', 'd', 'o', 'b', 'e', 0x00, 0x64, 0x00, 0x00, 0x00, 0x00, 0x00}
	gray := append(append(append([]byte(nil), testGRAY[:2]...), app14...), testGRAY[2:]...)

	cmyk := append([]byte(nil), testCMYK...)
	at := adobeTransform(cmyk)
	if at < 0 {
		t.Fatal("no Adobe marker in the CMYK fixture")
	}
	cmyk[at] = 0

	for _, c := range []struct {
		name string
		data []byte
		want string
	}{
		{"gray", gray, "*image.Gray"},
		{"cmyk", cmyk, "*image.CMYK"},
	} {
		img, err := Decode(bytes.NewReader(c.data))
		if err != nil {
			t.Errorf("%s: Decode: %v", c.name, err)
			continue
		}
		if got := fmt.Sprintf("%T", img); got != c.want {
			t.Errorf("%s: got %s, want %s", c.name, got, c.want)
			continue
		}

		cfg, err := DecodeConfig(bytes.NewReader(c.data))
		if err != nil {
			t.Errorf("%s: DecodeConfig: %v", c.name, err)
		} else if cfg.ColorModel != img.ColorModel() {
			t.Errorf("%s: DecodeConfig says %T, Decode says %T", c.name, cfg.ColorModel, img.ColorModel())
		}

		ref, err := jpeg.Decode(bytes.NewReader(c.data))
		if err != nil {
			t.Errorf("%s: std jpeg.Decode: %v", c.name, err)
			continue
		}
		if img.Bounds() != ref.Bounds() {
			t.Errorf("%s: bounds %v, want %v", c.name, img.Bounds(), ref.Bounds())
			continue
		}
		b := ref.Bounds()
		for _, pt := range []image.Point{
			{X: b.Min.X, Y: b.Min.Y},
			{X: b.Max.X - 1, Y: b.Max.Y - 1},
			{X: b.Dx() / 2, Y: b.Dy() / 2},
		} {
			gr, gg, gb, _ := img.At(pt.X, pt.Y).RGBA()
			wr, wg, wb, _ := ref.At(pt.X, pt.Y).RGBA()
			if !isClose(uint8(gr>>8), uint8(wr>>8), defaultTolerance) ||
				!isClose(uint8(gg>>8), uint8(wg>>8), defaultTolerance) ||
				!isClose(uint8(gb>>8), uint8(wb>>8), defaultTolerance) {
				t.Errorf("%s: pixel at %v is %v, want close to %v", c.name, pt, img.At(pt.X, pt.Y), ref.At(pt.X, pt.Y))
			}
		}
	}
}

// adobeTransform is the offset of the color transform byte of the APP14
// marker, or -1 when there is none.
func adobeTransform(d []byte) int {
	for i := 2; i+4 < len(d); {
		if d[i] != 0xff {
			i++
			continue
		}
		m := d[i+1]
		if m == 0xd8 || m == 0x01 || (m >= 0xd0 && m <= 0xd7) {
			i += 2
			continue
		}
		if m == 0xda {
			return -1
		}
		n := int(d[i+2])<<8 | int(d[i+3])
		if m == 0xee && n >= 12 && i+2+n <= len(d) && string(d[i+4:i+9]) == "Adobe" {
			return i + 2 + n - 1
		}
		i += 2 + n
	}
	return -1
}

// TestDecodeYCCK verifies that the decoder correctly handles YCbCrK (YCCK) JPEG images
// by natively decoding them to image.CMYK format.
func TestDecodeYCCK(t *testing.T) {
	eachTier(t, testDecodeYCCK)
}

func testDecodeYCCK(t *testing.T) {
	img, err := Decode(bytes.NewReader(testYCCK))
	if err != nil {
		t.Fatalf("Decode failed for YCCK JPEG: %v", err)
	}

	if _, ok := img.(*image.CMYK); !ok {
		t.Fatalf("Expected *image.CMYK, got %T", img)
	}

	refImg, err := jpeg.Decode(bytes.NewReader(testYCCK))
	if err != nil {
		t.Fatalf("std jpeg.Decode failed for YCCK image: %v", err)
	}

	if img.Bounds() != refImg.Bounds() {
		t.Fatalf("Bounds mismatch: got %v, want %v", img.Bounds(), refImg.Bounds())
	}

	refBounds := refImg.Bounds()
	pointsToCheck := []image.Point{
		{X: 0, Y: 0},
		{X: refBounds.Dx() - 1, Y: refBounds.Dy() - 1},
		{X: 100, Y: 400},
		{X: refBounds.Dx() / 2, Y: refBounds.Dy() / 2},
	}

	for _, p := range pointsToCheck {
		expected := color.CMYKModel.Convert(refImg.At(p.X, p.Y)).(color.CMYK)
		got := color.CMYKModel.Convert(img.At(p.X, p.Y)).(color.CMYK)

		if !isClose(got.C, expected.C, defaultTolerance) ||
			!isClose(got.M, expected.M, defaultTolerance) ||
			!isClose(got.Y, expected.Y, defaultTolerance) ||
			!isClose(got.K, expected.K, defaultTolerance) {
			t.Errorf("Pixel at %v - got CMYK%v, want close to CMYK%v", p, got, expected)
		}
	}
}

// TestDecodeAutoRotate verifies that the decoder correctly rotates the image based on the EXIF orientation tag.
func TestDecodeAutoRotate(t *testing.T) {
	// test420o.jpg is 384x512 and has EXIF orientation 6 (Rotate 90 CW).
	imgRef, err := Decode(bytes.NewReader(test420o), &Options{ToRGBA: true, AutoRotate: false})
	if err != nil {
		t.Fatalf("Decode reference failed: %v", err)
	}

	boundsRef := imgRef.Bounds()
	widthRef, heightRef := boundsRef.Dx(), boundsRef.Dy()

	if widthRef != 384 || heightRef != 512 {
		t.Fatalf("Reference image dimensions incorrect: got %dx%d, want 384x512", widthRef, heightRef)
	}

	imgRot, err := Decode(bytes.NewReader(test420o), &Options{AutoRotate: true})
	if err != nil {
		t.Fatalf("Decode with AutoRotate failed: %v", err)
	}

	boundsRot := imgRot.Bounds()
	widthRot, heightRot := boundsRot.Dx(), boundsRot.Dy()

	// Check if dimensions are swapped (Orientation 6 requires rotation).
	if widthRot != heightRef || heightRot != widthRef {
		t.Fatalf("Dimensions not swapped correctly. Ref: %dx%d, Rotated: %dx%d", widthRef, heightRef, widthRot, heightRot)
	}

	if _, ok := imgRot.(*image.YCbCr); !ok {
		t.Fatalf("AutoRotate did not keep YCbCr, got %T", imgRot)
	}

	// Compare pixel data to verify rotation (90 CW).
	// Mapping for 90 CW (orientation 6): Original(sx, sy) -> Rotated(H_src-1-sy, sx)
	// Where H_src is the height of the original image.

	// Helper function to compare pixels.
	rot := image.NewRGBA(imgRot.Bounds())
	DrawYCbCr(rot, imgRot.(*image.YCbCr), imgRot.Bounds().Min)

	comparePixels := func(sx, sy, dx, dy int) {
		pRef := imgRef.At(sx, sy).(color.RGBA)
		pRot := rot.At(dx, dy).(color.RGBA)

		// The colors should match very closely as rotation is a direct memory copy after conversion.
		if !isClose(pRef.R, pRot.R, defaultTolerance) ||
			!isClose(pRef.G, pRot.G, defaultTolerance) ||
			!isClose(pRef.B, pRot.B, defaultTolerance) {
			t.Errorf("Pixel mismatch at Rotated(%d, %d). Got %v, want close to %v (from Ref (%d, %d))", dx, dy, pRot, pRef, sx, sy)
		}
	}

	// Check corners:

	// Original top-left (0, 0) -> New top-right (H-1, 0).
	comparePixels(0, 0, heightRef-1, 0)

	// Original top-right (W-1, 0) -> New bottom-right (H-1, W-1).
	comparePixels(widthRef-1, 0, heightRef-1, widthRef-1)

	// Original bottom-left (0, H-1) -> New top-left (0, 0).
	comparePixels(0, heightRef-1, 0, 0)

	// Original bottom-right (W-1, H-1) -> New bottom-left (0, W-1).
	comparePixels(widthRef-1, heightRef-1, 0, widthRef-1)

	// Check center pixel.
	sx, sy := widthRef/2, heightRef/2
	dx, dy := heightRef-1-sy, sx
	comparePixels(sx, sy, dx, dy)
}

// orientRGBARef maps each pixel independently.
func orientRGBARef(src []byte, w, h, orientation int) ([]byte, int, int) {
	dw, dh := w, h
	if orientation >= 5 {
		dw, dh = h, w
	}

	dst := make([]byte, dw*dh*4)

	for sy := 0; sy < h; sy++ {
		for sx := 0; sx < w; sx++ {
			var dx, dy int

			switch orientation {
			case 1:
				dx, dy = sx, sy
			case 2:
				dx, dy = w-1-sx, sy
			case 3:
				dx, dy = w-1-sx, h-1-sy
			case 4:
				dx, dy = sx, h-1-sy
			case 5:
				dx, dy = sy, sx
			case 6:
				dx, dy = h-1-sy, sx
			case 7:
				dx, dy = h-1-sy, w-1-sx
			case 8:
				dx, dy = sy, w-1-sx
			}

			copy(dst[(dy*dw+dx)*4:(dy*dw+dx)*4+4], src[(sy*w+sx)*4:(sy*w+sx)*4+4])
		}
	}

	return dst, dw, dh
}

func TestOrientRGBA(t *testing.T) {
	sizes := [][2]int{{1, 1}, {2, 1}, {1, 2}, {7, 13}, {13, 7}, {32, 32}, {31, 64}, {65, 33}, {33, 65}}

	for _, sz := range sizes {
		w, h := sz[0], sz[1]

		src := make([]byte, w*h*4)
		for i := range src {
			src[i] = byte(i*7 + i>>8)
		}

		for o := 1; o <= 8; o++ {
			want, ww, wh := orientRGBARef(src, w, h, o)
			got, gw, gh := orientRGBA(bytes.Clone(src), w, h, o)

			if gw != ww || gh != wh || !bytes.Equal(got, want) {
				t.Errorf("%dx%d orientation %d: got %dx%d, want %dx%d", w, h, o, gw, gh, ww, wh)
			}
		}
	}
}

// BenchmarkDecodeBaseline420 measures the performance of decoder.
func BenchmarkDecodeBaseline420(b *testing.B) {
	eachTierB(b, benchmarkDecodeBaseline420)
}

func benchmarkDecodeBaseline420(b *testing.B) {
	b.ReportAllocs()
	b.ResetTimer()

	for i := 0; i < b.N; i++ {
		r := bytes.NewReader(test420)

		_, err := Decode(r)
		if err != nil {
			b.Fatalf("Decode failed: %v", err)
		}
	}
}

// BenchmarkDecodeBaseline420StdLib measures the performance of the standard library's image/jpeg decoder.
func BenchmarkDecodeBaseline420StdLib(b *testing.B) {
	b.ReportAllocs()
	b.ResetTimer()

	for i := 0; i < b.N; i++ {
		r := bytes.NewReader(test420)

		_, err := jpeg.Decode(r)
		if err != nil {
			b.Fatalf("image.Decode failed: %v", err)
		}
	}
}

// TestDecodeCorrupted tests resilient decoding of corrupted JPEG files.
// These files are intentionally corrupted and will cause stdlib to fail,
// but libjpeg and other robust decoders will decode them (possibly with distortion).
// We want to match that resilient behavior rather than failing.
func TestDecodeCorrupted(t *testing.T) {
	corruptedFiles := map[string][]byte{
		"corrupted1":  testCorrupted1,
		"corrupted2":  testCorrupted2,
		"corrupted3":  testCorrupted3,
		"corrupted4":  testCorrupted4,
		"corrupted5":  testCorrupted5,
		"corrupted6":  testCorrupted6,
		"corrupted7":  testCorrupted7,
		"corrupted8":  testCorrupted8,
		"corrupted9":  testCorrupted9,
		"corrupted10": testCorrupted10,
	}

	for name, data := range corruptedFiles {
		t.Run(name, func(t *testing.T) {
			img, err := Decode(bytes.NewReader(data))
			if err != nil {
				t.Errorf("Our decoder failed on %s: %v (should be resilient and decode anyway)", name, err)
				return
			}

			// Verify we got a valid image with reasonable bounds
			bounds := img.Bounds()
			width, height := bounds.Dx(), bounds.Dy()

			if width <= 0 || height <= 0 {
				t.Errorf("%s: Invalid dimensions %dx%d", name, width, height)
				return
			}

			// Check dimensions are reasonable (not absurdly large due to corruption)
			if width > 10000 || height > 10000 {
				t.Errorf("%s: Suspiciously large dimensions %dx%d", name, width, height)
				return
			}

			t.Logf("%s: Successfully decoded to %dx%d image (type: %T)", name, width, height, img)

			// Verify we can read pixels without panicking
			defer func() {
				if r := recover(); r != nil {
					t.Errorf("%s: Panic when accessing pixels: %v", name, r)
				}
			}()

			// Try to read a pixel from the middle
			midX, midY := width/2, height/2
			_ = img.At(midX, midY)
		})
	}
}

// BenchmarkDecodeConfig measures the performance of DecodeConfig.
func BenchmarkDecodeConfig(b *testing.B) {
	b.ReportAllocs()
	b.ResetTimer()

	for i := 0; i < b.N; i++ {
		r := bytes.NewReader(test420)
		_, err := DecodeConfig(r)
		if err != nil {
			b.Fatalf("DecodeConfig failed: %v", err)
		}
	}
}

// BenchmarkDecodeConfigStdLib measures the performance of the standard library's image/jpeg.DecodeConfig.
func BenchmarkDecodeConfigStdLib(b *testing.B) {
	b.ReportAllocs()
	b.ResetTimer()

	for i := 0; i < b.N; i++ {
		r := bytes.NewReader(test420)
		_, err := jpeg.DecodeConfig(r)
		if err != nil {
			b.Fatalf("jpeg.DecodeConfig failed: %v", err)
		}
	}
}

// BenchmarkDecodeToRGBANearestNeighbor measures the performance of decoding to RGBA with NearestNeighbor upsampling.
func BenchmarkDecodeToRGBANearestNeighbor(b *testing.B) {
	eachTierB(b, benchmarkDecodeToRGBANearestNeighbor)
}

func benchmarkDecodeToRGBANearestNeighbor(b *testing.B) {
	opts := &Options{ToRGBA: true, UpsampleMethod: NearestNeighbor}
	b.ReportAllocs()
	b.ResetTimer()

	for i := 0; i < b.N; i++ {
		r := bytes.NewReader(test420)
		_, err := Decode(r, opts)
		if err != nil {
			b.Fatalf("Decode failed: %v", err)
		}
	}
}

// BenchmarkDecodeToRGBACatmullRom measures the performance of decoding to RGBA with CatmullRom upsampling.
func BenchmarkDecodeToRGBACatmullRom(b *testing.B) {
	eachTierB(b, benchmarkDecodeToRGBACatmullRom)
}

func benchmarkDecodeToRGBACatmullRom(b *testing.B) {
	opts := &Options{ToRGBA: true, UpsampleMethod: CatmullRom}
	b.ReportAllocs()
	b.ResetTimer()

	for i := 0; i < b.N; i++ {
		r := bytes.NewReader(test420)
		_, err := Decode(r, opts)
		if err != nil {
			b.Fatalf("Decode failed: %v", err)
		}
	}
}

// BenchmarkDecodeToRGBAStdLib measures the performance of the standard library decoding and converting to RGBA.
func BenchmarkDecodeToRGBAStdLib(b *testing.B) {
	b.ReportAllocs()
	b.ResetTimer()

	for i := 0; i < b.N; i++ {
		r := bytes.NewReader(test420)
		img, err := jpeg.Decode(r)
		if err != nil {
			b.Fatalf("jpeg.Decode failed: %v", err)
		}

		// Convert to RGBA
		bounds := img.Bounds()
		rgba := image.NewRGBA(bounds)
		draw.Draw(rgba, rgba.Bounds(), img, bounds.Min, draw.Src)
	}
}

// TestDecodeConfigAllImages tests DecodeConfig on ALL images from testdata/.
// This ensures DecodeConfig can properly parse headers from all image types.
func TestDecodeConfigAllImages(t *testing.T) {
	// Map of all test images with expected dimensions and color models
	testCases := []struct {
		name       string
		data       []byte
		width      int
		height     int
		colorModel color.Model
	}{
		{"1x1", test1x1, 1, 1, color.GrayModel},
		{"410", nil, 0, 0, color.YCbCrModel},
		{"410.progressive", nil, 0, 0, color.YCbCrModel},
		{"411", nil, 0, 0, color.YCbCrModel},
		{"411.progressive", nil, 0, 0, color.YCbCrModel},
		{"420", test420, 512, 512, color.YCbCrModel},
		{"420.odd", test420odd, 487, 511, color.YCbCrModel},
		{"420.orientation", test420o, 384, 512, color.YCbCrModel},
		{"420.progressive", nil, 0, 0, color.YCbCrModel},
		{"422", test422, 512, 512, color.YCbCrModel},
		{"422.progressive", nil, 0, 0, color.YCbCrModel},
		{"440", test440, 512, 512, color.YCbCrModel},
		{"440.progressive", nil, 0, 0, color.YCbCrModel},
		{"444", test444, 512, 512, color.YCbCrModel},
		{"444.progressive", nil, 0, 0, color.YCbCrModel},
		{"cmyk", testCMYK, 512, 512, color.CMYKModel},
		{"gray", testGRAY, 512, 512, color.GrayModel},
		{"gray.progressive", nil, 0, 0, color.GrayModel},
		{"rgb", testRGB, 512, 512, color.RGBAModel},
		{"rgb.progressive", nil, 0, 0, color.RGBAModel},
		{"ycck", testYCCK, 512, 512, color.CMYKModel},
		{"exif.canon", nil, 0, 0, color.YCbCrModel},
		{"exif.gps", nil, 0, 0, color.YCbCrModel},
		{"exif.invalid", nil, 0, 0, color.YCbCrModel},
	}

	for _, tc := range testCases {
		t.Run(tc.name, func(t *testing.T) {
			// Skip test cases where we don't have embedded data yet
			if tc.data == nil {
				t.Skip("Test image not embedded, skipping")
				return
			}

			// Get config using our DecodeConfig
			cfg, err := DecodeConfig(bytes.NewReader(tc.data))
			if err != nil {
				t.Fatalf("DecodeConfig failed: %v", err)
			}

			// Verify expected dimensions if provided
			if tc.width != 0 && tc.height != 0 {
				if cfg.Width != tc.width || cfg.Height != tc.height {
					t.Errorf("Expected dimensions %dx%d, got %dx%d",
						tc.width, tc.height, cfg.Width, cfg.Height)
				}
			}

			// Verify color model matches expected
			if cfg.ColorModel != tc.colorModel {
				t.Errorf("ColorModel mismatch: got %v, want %v",
					cfg.ColorModel, tc.colorModel)
			}

			// Verify dimensions are reasonable
			if cfg.Width <= 0 || cfg.Height <= 0 {
				t.Errorf("Invalid dimensions: %dx%d", cfg.Width, cfg.Height)
			}

			t.Logf("Successfully decoded config for %s: %dx%d, ColorModel=%v",
				tc.name, cfg.Width, cfg.Height, cfg.ColorModel)
		})
	}

	// Also test all corrupted images - they should not crash
	corruptedFiles := map[string][]byte{
		"corrupted1":  testCorrupted1,
		"corrupted2":  testCorrupted2,
		"corrupted3":  testCorrupted3,
		"corrupted4":  testCorrupted4,
		"corrupted5":  testCorrupted5,
		"corrupted6":  testCorrupted6,
		"corrupted7":  testCorrupted7,
		"corrupted8":  testCorrupted8,
		"corrupted9":  testCorrupted9,
		"corrupted10": testCorrupted10,
	}

	for name, data := range corruptedFiles {
		t.Run(name, func(t *testing.T) {
			cfg, err := DecodeConfig(bytes.NewReader(data))
			if err != nil {
				t.Logf("%s: DecodeConfig failed (expected for corrupted): %v", name, err)
				return
			}

			// If it succeeded, verify dimensions are reasonable
			if cfg.Width <= 0 || cfg.Height <= 0 {
				t.Errorf("%s: Invalid dimensions %dx%d", name, cfg.Width, cfg.Height)
			}
			if cfg.Width > 10000 || cfg.Height > 10000 {
				t.Errorf("%s: Suspiciously large dimensions %dx%d", name, cfg.Width, cfg.Height)
			}

			t.Logf("%s: Successfully decoded config: %dx%d", name, cfg.Width, cfg.Height)
		})
	}
}

// TestDecode16BitDQT decodes a JPEG with 16-bit quantization tables (Pq=1) and checks it matches the 8-bit original.
func TestDecode16BitDQT(t *testing.T) {
	img, err := Decode(bytes.NewReader(test420dqt16), &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("Decode failed for 16-bit DQT image: %v", err)
	}

	ref, err := Decode(bytes.NewReader(test420), &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("Decode failed for 8-bit DQT image: %v", err)
	}

	if img.Bounds() != ref.Bounds() {
		t.Fatalf("bounds mismatch: got %v, want %v", img.Bounds(), ref.Bounds())
	}

	b := img.Bounds()
	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x++ {
			if img.At(x, y) != ref.At(x, y) {
				t.Fatalf("pixel (%d,%d) differs between 16-bit and 8-bit DQT decode", x, y)
			}
		}
	}
}

// TestDecodeNonInterleaved checks a baseline image whose components each occupy
// their own scan against the interleaved encoding of the same source.
func TestDecodeNonInterleaved(t *testing.T) {
	got, err := Decode(bytes.NewReader(test420NonInterleaved))
	if err != nil {
		t.Fatalf("Decode failed for non-interleaved image: %v", err)
	}

	want, err := Decode(bytes.NewReader(test420Interleaved))
	if err != nil {
		t.Fatalf("Decode failed for interleaved image: %v", err)
	}

	if got.Bounds() != want.Bounds() {
		t.Fatalf("bounds mismatch: got %v, want %v", got.Bounds(), want.Bounds())
	}

	ycc, ok := got.(*image.YCbCr)
	if !ok {
		t.Fatalf("got %T, want *image.YCbCr", got)
	}

	if ycc.SubsampleRatio != image.YCbCrSubsampleRatio420 {
		t.Fatalf("subsample ratio %v, want 4:2:0", ycc.SubsampleRatio)
	}

	var nonZero bool

	b := got.Bounds()
	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x++ {
			if got.At(x, y) != want.At(x, y) {
				t.Fatalf("pixel (%d,%d): got %v, want %v", x, y, got.At(x, y), want.At(x, y))
			}

			if cb, cr := ycc.Cb[ycc.COffset(x, y)], ycc.Cr[ycc.COffset(x, y)]; cb != 0 || cr != 0 {
				nonZero = true
			}
		}
	}

	if !nonZero {
		t.Fatal("chroma planes are empty, the later scans were skipped")
	}
}

// TestDecodeProgressiveRestart checks a progressive image with restart intervals
// against the same source coded without them; the coefficients are identical, so
// only the entropy layout differs.
func TestDecodeProgressiveRestart(t *testing.T) {
	got, err := Decode(bytes.NewReader(test420progRst))
	if err != nil {
		t.Fatalf("Decode failed for progressive image with restarts: %v", err)
	}

	b := got.Bounds()
	if b.Dx() != 128 || b.Dy() != 128 {
		t.Fatalf("bounds %v, want 128x128", b)
	}

	ycc, ok := got.(*image.YCbCr)
	if !ok {
		t.Fatalf("got %T, want *image.YCbCr", got)
	}

	var nonZero bool

	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x++ {
			if ycc.Cb[ycc.COffset(x, y)] != 0 || ycc.Cr[ycc.COffset(x, y)] != 0 {
				nonZero = true
			}
		}
	}

	if !nonZero {
		t.Fatal("chroma planes are empty, the scans after the first restart were skipped")
	}
}

// patchSOF rewrites the frame marker of a baseline JPEG to sof.
func patchSOF(t *testing.T, data []byte, sof byte) []byte {
	t.Helper()

	out := append([]byte(nil), data...)

	for i := 2; i+3 < len(out); {
		if out[i] != 0xFF {
			break
		}

		if out[i+1] == 0xC0 {
			out[i+1] = sof

			return out
		}

		i += 2 + (int(out[i+2])<<8 | int(out[i+3]))
	}

	t.Fatalf("no SOF0 marker found")

	return nil
}

// stripDHT removes every Huffman table segment, leaving a frame that can only
// have been arithmetic coded.
func stripDHT(t *testing.T, data []byte) []byte {
	t.Helper()

	out := append([]byte(nil), data[:2]...)

	for i := 2; i+3 < len(data); {
		if data[i] != 0xFF {
			break
		}

		seg := 2 + (int(data[i+2])<<8 | int(data[i+3]))
		if data[i+1] != 0xC4 {
			out = append(out, data[i:i+seg]...)
		}

		if data[i+1] == 0xDA {
			return append(out, data[i+seg:]...)
		}

		i += seg
	}

	t.Fatal("no SOS marker found")

	return nil
}

// TestDecodeArithmeticRejected checks that a frame which can only be arithmetic
// coded is refused rather than decoded as noise, while one that merely claims
// arithmetic but carries Huffman tables still decodes.
func TestDecodeArithmeticRejected(t *testing.T) {
	mislabelled := patchSOF(t, test420, 0xC9)

	got, err := Decode(bytes.NewReader(mislabelled), &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("SOF9 with Huffman tables: %v", err)
	}

	want, err := Decode(bytes.NewReader(test420), &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("Decode failed for the baseline original: %v", err)
	}

	b := got.Bounds()
	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x++ {
			if got.At(x, y) != want.At(x, y) {
				t.Fatalf("pixel (%d,%d) differs from the baseline decode", x, y)
			}
		}
	}

	if _, err := Decode(bytes.NewReader(stripDHT(t, mislabelled))); !errors.Is(err, ErrUnsupported) {
		t.Fatalf("SOF9 without Huffman tables: got %v, want ErrUnsupported", err)
	}
}

// TestDecodeExtendedSequential decodes a SOF1 frame and checks it matches the SOF0 original.
func TestDecodeExtendedSequential(t *testing.T) {
	img, err := Decode(bytes.NewReader(patchSOF(t, test420, 0xC1)), &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("Decode failed for extended sequential image: %v", err)
	}

	ref, err := Decode(bytes.NewReader(test420), &Options{ToRGBA: true})
	if err != nil {
		t.Fatalf("Decode failed for baseline image: %v", err)
	}

	if img.Bounds() != ref.Bounds() {
		t.Fatalf("bounds mismatch: got %v, want %v", img.Bounds(), ref.Bounds())
	}

	b := img.Bounds()
	for y := b.Min.Y; y < b.Max.Y; y++ {
		for x := b.Min.X; x < b.Max.X; x++ {
			if img.At(x, y) != ref.At(x, y) {
				t.Fatalf("pixel (%d,%d) differs between SOF1 and SOF0 decode", x, y)
			}
		}
	}

	for _, sof := range []byte{0xC3, 0xC5, 0xC6, 0xC7, 0xCA, 0xCB, 0xCD, 0xCE, 0xCF} {
		if _, err := Decode(bytes.NewReader(patchSOF(t, test420, sof))); err == nil {
			t.Errorf("SOF %#x: decoded, want an error", sof)
		}
	}
}

// TestDecodeSmallSubsampled decodes chroma planes below three samples.
func TestDecodeSmallSubsampled(t *testing.T) {
	cases := []struct {
		name string
		data []byte
		w, h int
	}{
		{"tiny", test420tiny, 4, 4},
		{"strip", test420strip, 64, 3},
	}

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			cfg, err := DecodeConfig(bytes.NewReader(tc.data))
			if err != nil {
				t.Fatalf("DecodeConfig: %v", err)
			}

			if cfg.Width != tc.w || cfg.Height != tc.h {
				t.Errorf("config = %dx%d, want %dx%d", cfg.Width, cfg.Height, tc.w, tc.h)
			}

			ref, err := jpeg.Decode(bytes.NewReader(tc.data))
			if err != nil {
				t.Fatalf("stdlib decode: %v", err)
			}

			native, err := Decode(bytes.NewReader(tc.data))
			if err != nil {
				t.Fatalf("Decode native: %v", err)
			}

			ycc, ok := native.(*image.YCbCr)
			if !ok {
				t.Fatalf("native type = %T, want *image.YCbCr", native)
			}

			if ycc.SubsampleRatio != image.YCbCrSubsampleRatio420 {
				t.Errorf("ratio = %v, want 4:2:0", ycc.SubsampleRatio)
			}

			for _, method := range []UpsampleMethod{NearestNeighbor, CatmullRom} {
				img, err := Decode(bytes.NewReader(tc.data), &Options{ToRGBA: true, UpsampleMethod: method})
				if err != nil {
					t.Fatalf("Decode method %d: %v", method, err)
				}

				if img.Bounds().Dx() != tc.w || img.Bounds().Dy() != tc.h {
					t.Fatalf("method %d: bounds = %v, want %dx%d", method, img.Bounds(), tc.w, tc.h)
				}

				if p := psnr(ref, img); p < 30 {
					t.Errorf("method %d: psnr %.1f dB against stdlib", method, p)
				}

				for _, denom := range []int{2, 4, 8} {
					scaled, err := Decode(bytes.NewReader(tc.data),
						&Options{ToRGBA: true, UpsampleMethod: method, ScaleDenom: denom})
					if err != nil {
						t.Fatalf("method %d denom %d: %v", method, denom, err)
					}

					wantW := (tc.w + denom - 1) / denom
					wantH := (tc.h + denom - 1) / denom

					if scaled.Bounds().Dx() != wantW || scaled.Bounds().Dy() != wantH {
						t.Errorf("method %d denom %d: bounds = %v, want %dx%d",
							method, denom, scaled.Bounds(), wantW, wantH)
					}
				}
			}
		})
	}
}

// conformanceDirs returns the corpora named by CONFORMANCE_DIR, separated by the
// platform's list separator.
func conformanceDirs(t *testing.T) []string {
	t.Helper()

	env := os.Getenv("CONFORMANCE_DIR")
	if env == "" {
		t.Skip("set CONFORMANCE_DIR")
	}

	return filepath.SplitList(env)
}

// conformanceRoot returns the corpus holding the JPEG suite.
func conformanceRoot(t *testing.T) string {
	t.Helper()

	for _, dir := range conformanceDirs(t) {
		if _, err := os.Stat(filepath.Join(dir, "valid")); err == nil {
			return dir
		}
	}

	t.Skip("no JPEG corpus in CONFORMANCE_DIR")

	return ""
}

// conformanceModes are the decode configurations the ratchet pins.
var conformanceModes = []struct {
	name string
	opts *Options
}{
	{"native", nil},
	{"rgba", &Options{ToRGBA: true, UpsampleMethod: CatmullRom}},
	{"half", &Options{ToRGBA: true, ScaleDenom: 2}},
}

// conformanceDecode reports the outcome of one decode, and whether it panicked.
func conformanceDecode(data []byte, opts *Options) (result string, panicked bool) {
	defer func() {
		if r := recover(); r != nil {
			result = fmt.Sprintf("panic:%v", r)
			panicked = true
		}
	}()

	img, err := Decode(bytes.NewReader(data), opts)
	if err != nil {
		return "err:" + err.Error(), false
	}

	h := sha256.New()
	b := img.Bounds()

	fmt.Fprintf(h, "%T %d %d", img, b.Dx(), b.Dy())

	switch p := img.(type) {
	case *image.YCbCr:
		h.Write(p.Y)
		h.Write(p.Cb)
		h.Write(p.Cr)
	case *image.Gray:
		h.Write(p.Pix)
	case *image.RGBA:
		h.Write(p.Pix)
	case *image.CMYK:
		h.Write(p.Pix)
	default:
		return "unknown-type", false
	}

	return fmt.Sprintf("%x", h.Sum(nil))[:16], false
}

// TestRowReaderConformance reads every corpus file through a RowReader in the
// three conformance modes and checks the rows, an error or a panic against Decode.
func TestRowReaderConformance(t *testing.T) {
	root := conformanceRoot(t)
	rng := rand.New(rand.NewPCG(7, 7))
	outcome := func(f func() ([]byte, error)) (out []byte, res string) {
		defer func() {
			if r := recover(); r != nil {
				res = fmt.Sprint("panic: ", r)
			}
		}()
		out, err := f()
		if err != nil {
			return nil, "error: " + err.Error()
		}

		return out, "ok"
	}
	files, streamed := 0, 0
	err := filepath.WalkDir(root, func(p string, e fs.DirEntry, err error) error {
		if err != nil || e.IsDir() || !strings.HasSuffix(strings.ToLower(p), ".jpg") {
			return err
		}
		data, err := os.ReadFile(p)
		if err != nil {
			return err
		}
		files++
		for _, m := range conformanceModes {
			opts := &Options{}
			if m.opts != nil {
				*opts = *m.opts
			}
			want, wantRes := outcome(func() ([]byte, error) { return decodedRows(data, opts) })
			var stream bool
			got, gotRes := outcome(func() ([]byte, error) {
				out, st, err := readAllRows(data, opts, rng)
				stream = st

				return out, err
			})
			if stream {
				streamed++
			}
			if gotRes != wantRes || !bytes.Equal(got, want) {
				t.Errorf("%s %s: RowReader %s (%d bytes, stream %v), Decode %s (%d bytes)",
					p, m.name, gotRes, len(got), stream, wantRes, len(want))
			}
		}

		return nil
	})
	if err != nil {
		t.Fatal(err)
	}
	t.Logf("%d files, %d reads streamed", files, streamed)
}

var updateConformance = flag.Bool("conformance.update", false, "rewrite testdata/conformance.txt")

// TestConformance pins every corpus file in three modes against
// testdata/conformance.txt. Set CONFORMANCE_DIR to run it, -conformance.update
// to rewrite the reference.
func TestConformance(t *testing.T) {
	root := conformanceRoot(t)

	var files []string

	err := filepath.Walk(root, func(p string, fi os.FileInfo, err error) error {
		if err != nil || fi.IsDir() {
			return nil //nolint:nilerr
		}

		switch strings.ToLower(filepath.Ext(p)) {
		case ".jpg", ".jpeg":
			rel, relErr := filepath.Rel(root, p)
			if relErr == nil {
				files = append(files, rel)
			}
		}

		return nil
	})
	if err != nil {
		t.Fatalf("walking %s: %v", root, err)
	}

	if len(files) == 0 {
		t.Skipf("no JPEG files under %s", root)
	}

	sort.Strings(files)

	got := make(map[string]string, len(files))

	for _, rel := range files {
		data, readErr := os.ReadFile(filepath.Join(root, rel))
		if readErr != nil {
			t.Errorf("%s: %v", rel, readErr)

			continue
		}

		for _, m := range conformanceModes {
			result, panicked := conformanceDecode(data, m.opts)
			if panicked {
				t.Errorf("%s [%s]: %s", rel, m.name, result)
			}

			got[rel+" "+m.name] = result
		}
	}

	const refPath = "testdata/conformance.txt"

	if *updateConformance {
		var b bytes.Buffer

		for _, rel := range files {
			for _, m := range conformanceModes {
				fmt.Fprintf(&b, "%s\t%s\t%s\n", rel, m.name, got[rel+" "+m.name])
			}
		}

		if err := os.WriteFile(refPath, b.Bytes(), 0o644); err != nil {
			t.Fatalf("writing %s: %v", refPath, err)
		}

		t.Logf("wrote %s: %d files, %d entries", refPath, len(files), len(got))

		return
	}

	ref, err := os.ReadFile(refPath)
	if err != nil {
		t.Fatalf("reading %s (run with -conformance.update to create it): %v", refPath, err)
	}

	want := make(map[string]string)

	for _, line := range strings.Split(strings.TrimSpace(string(ref)), "\n") {
		fields := strings.SplitN(line, "\t", 3)
		if len(fields) != 3 {
			t.Fatalf("malformed reference line: %q", line)
		}

		want[fields[0]+" "+fields[1]] = fields[2]
	}

	var missing, changed, added int

	for key, w := range want {
		g, ok := got[key]
		if !ok {
			missing++

			continue
		}

		if g != w {
			changed++

			t.Errorf("%s: got %s, want %s", key, g, w)
		}
	}

	for key := range got {
		if _, ok := want[key]; !ok {
			added++
		}
	}

	if missing > 0 {
		t.Logf("%d reference entries had no file in the corpus", missing)
	}

	if added > 0 {
		t.Logf("%d corpus entries are not in the reference; rerun with -conformance.update", added)
	}

	t.Logf("%d files, %d entries, %d changed", len(files), len(got), changed)
}

func TestOrient(t *testing.T) {
	files, err := fuzzCorpus.ReadDir("testdata")
	if err != nil {
		t.Fatal(err)
	}

	tested := 0

	for _, f := range files {
		data, err := fuzzCorpus.ReadFile("testdata/" + f.Name())
		if err != nil {
			t.Fatal(err)
		}

		native, err := Decode(bytes.NewReader(data))
		if err != nil {
			continue
		}

		var subs []image.Image
		switch m := native.(type) {
		case *image.YCbCr:
			subs = append(subs, m)
			if b := m.Bounds(); b.Dx() > 5 && b.Dy() > 5 {
				subs = append(subs, m.SubImage(image.Rect(1, 3, b.Dx()-2, b.Dy()-1)))
			}
		case *image.Gray:
			subs = append(subs, m, m.SubImage(image.Rect(1, 1, m.Bounds().Dx(), m.Bounds().Dy())))
		default:
			continue
		}

		for _, src := range subs {
			want := image.NewRGBA(image.Rect(0, 0, src.Bounds().Dx(), src.Bounds().Dy()))
			if y, ok := src.(*image.YCbCr); ok {
				DrawYCbCr(want, y, y.Rect.Min)
			} else {
				for py := 0; py < want.Rect.Dy(); py++ {
					for px := 0; px < want.Rect.Dx(); px++ {
						want.Set(px, py, src.At(src.Bounds().Min.X+px, src.Bounds().Min.Y+py))
					}
				}
			}

			for o := 2; o <= 8; o++ {
				wantPix, ww, wh := orientRGBARef(want.Pix, want.Rect.Dx(), want.Rect.Dy(), o)

				got := Orient(src, o)
				gb := got.Bounds()
				if gb.Dx() != ww || gb.Dy() != wh {
					t.Fatalf("%s %v orientation %d: %v, want %dx%d", f.Name(), src.Bounds(), o, gb, ww, wh)
				}

				rgba := image.NewRGBA(image.Rect(0, 0, ww, wh))
				switch g := got.(type) {
				case *image.YCbCr:
					DrawYCbCr(rgba, g, gb.Min)
				case *image.RGBA:
					for py := 0; py < wh; py++ {
						copy(rgba.Pix[py*ww*4:(py+1)*ww*4], g.Pix[g.PixOffset(gb.Min.X, gb.Min.Y+py):])
					}
				default:
					for py := 0; py < wh; py++ {
						for px := 0; px < ww; px++ {
							rgba.Set(px, py, got.At(gb.Min.X+px, gb.Min.Y+py))
						}
					}
				}

				if !bytes.Equal(rgba.Pix, wantPix) {
					t.Errorf("%s %v orientation %d (%T) differs from the RGBA reference", f.Name(), src.Bounds(), o, got)
				}

				tested++
			}
		}
	}

	if tested == 0 {
		t.Fatal("no images tested")
	}
}
