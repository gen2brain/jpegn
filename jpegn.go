/*
Package jpegn decodes and encodes JPEG images.

	img, err := jpegn.Decode(r)

[Decode] returns the image in its native color space, *[image.YCbCr],
*[image.Gray], *[image.CMYK] or *[image.RGBA]. The package registers itself
with [image.RegisterFormat], so [image.Decode] works once it is imported for
side effects.

It reads baseline and progressive JPEG, 8-bit, grayscale, YCbCr, RGB, CMYK and
YCCK, any power-of-two subsampling, and restart intervals. Truncated or corrupt
scan data decodes as far as it goes rather than failing, which is what a viewer
wants from a partial file. Arithmetic coding and 12-bit samples are refused
with [ErrUnsupported]; a broken file gives [ErrSyntax].

# Options

[Options] are passed to any of the decode functions and default to zero:

	img, err := jpegn.Decode(r, &jpegn.Options{
		ToRGBA:     true, // RGBA instead of the native color space
		AutoRotate: true, // apply the EXIF orientation
		ScaleDenom: 2,    // decode at half size
	})

[Options.ScaleDenom] downscales inside the inverse transform, so 2, 4 and 8
cost less than a full decode rather than more. [Options.UpsampleMethod] selects
the chroma filter for RGBA output, [NearestNeighbor] or the slower, smoother
[CatmullRom].

[DecodeConfig] reports the dimensions and color model without decoding the
image, as they are stored in the frame header and ignoring EXIF orientation.

# Encoding

[Encode] writes baseline JPEG by default:

	err := jpegn.Encode(w, img, &jpegn.EncodeOptions{Quality: 90})

Quality runs from 1 to 100 and zero selects [DefaultQuality].
[EncodeOptions.Subsampling] follows the source unless it is set, so an
*[image.YCbCr] keeps its native ratio and its planes are encoded without
resampling.

Three options trade encode time for size, and all three are off by default
because each changes the output:

	err := jpegn.Encode(w, img, &jpegn.EncodeOptions{
		Quality:              90,
		OptimizeCoding:       true, // Huffman tables from the real statistics
		Progressive:          true, // spectral selection and successive approximation
		AdaptiveQuantization: true, // drop coefficients the eye is least likely to miss
	})

[EncodeOptions.OptimizeCoding] saves about 4% at quality 50, rising to about
20% at quality 95. [EncodeOptions.Progressive] saves about 9% more on flat
color and hard edges, and little or nothing on detailed photographic content.
[EncodeOptions.AdaptiveQuantization] is jpegli's per-block dead zone, worth
about 10% again; it does not vary the quantization table, so the result is an
ordinary JPEG that any decoder reads. Together they are about 17% below plain
baseline at about 1.6x the encode time.

[EncodeOptions.RestartInterval] puts a restart marker every so many MCUs, which
bounds the damage a corrupt run of bytes can do.

# Metadata

[DecodeExif] parses the EXIF an image carries, and [RawExif] returns the APP1
segment whole. Both report [ErrNoEXIF] when the file has none.

	exif, err := jpegn.DecodeExif(r)

To carry metadata through a decode and re-encode, hand the raw segment back as
[EncodeOptions.Exif] and anything else, an ICC profile for instance, as
[EncodeOptions.Segments]. [EncodeOptions.ResetOrientation] rewrites the
orientation tag to 1, which is what an encoder that has already applied the
rotation should write.
*/
package jpegn

import (
	"bytes"
	"errors"
	"fmt"
	"image"
	"image/color"
	"io"
	"sync"
)

// Standard error types for JPEG decoding.
var (
	ErrNoJPEG             = errors.New("not a JPEG file")
	ErrNoEXIF             = errors.New("no EXIF data found")
	ErrUnsupported        = errors.New("unsupported format")
	ErrOutOfMemory        = errors.New("out of memory")
	ErrInternal           = errors.New("internal error")
	ErrSyntax             = errors.New("syntax error")
	ErrMissingHuffmanCode = errors.New("missing Huffman code")
	ErrInvalidSegment     = errors.New("invalid marker segment")
)

// UpsampleMethod defines the algorithm used for chroma upsampling.
type UpsampleMethod int

const (
	// NearestNeighbor is a fast but low-quality upsampling method.
	NearestNeighbor UpsampleMethod = iota
	// CatmullRom is a higher-quality bicubic upsampling method.
	CatmullRom
)

// Options specifies decoding parameters.
type Options struct {
	// ToRGBA forces RGBA output instead of the image's native color space.
	ToRGBA bool
	// UpsampleMethod selects the chroma upsampling algorithm, for RGBA output only.
	UpsampleMethod UpsampleMethod
	// AutoRotate applies the EXIF orientation, keeping the native color space except for CMYK.
	AutoRotate bool
	// ScaleDenom downscales during the IDCT. Valid values are 1, 2, 4 and 8; others are clamped.
	ScaleDenom int
}

// initialHeaderSize covers the APP markers that precede SOF in most images.
const initialHeaderSize = 16384 // 16KB should handle most images

// A pool for header-sized buffers to reduce allocations in DecodeConfig.
var headerBufferPool = sync.Pool{
	New: func() interface{} {
		// Allocate initial buffer for reading JPEG headers.
		b := make([]byte, initialHeaderSize)

		return &b
	},
}

// decoderPool is a pool of decoder structs to reduce allocation overhead.
var decoderPool = sync.Pool{
	New: func() interface{} {
		return newDecoder()
	},
}

// Interface to check if a reader knows its remaining length.
type readerWithLen interface {
	Len() int
}

// readAllData reads data from r, pre-allocating if the size is known.
func readAllData(r io.Reader) ([]byte, error) {
	if b, ok := r.(*bytes.Buffer); ok {
		return b.Bytes(), nil
	}

	// Pre-allocate buffer if the reader knows its remaining length.
	// This significantly reduces allocations compared to io.ReadAll for large images.
	if rl, ok := r.(readerWithLen); ok {
		size := rl.Len()
		if size > 0 {
			data := make([]byte, size)
			_, err := io.ReadFull(r, data)
			if err != nil {
				return nil, fmt.Errorf("failed to read image data: %w", err)
			}

			return data, nil
		}
	}

	// Fallback for readers that don't implement Len() (e.g., network streams, os.File) or were empty.
	return io.ReadAll(r)
}

// Decode reads a JPEG image from r and returns it as an [image.Image].
// It accepts an optional Options struct to control decoding parameters.
func Decode(r io.Reader, opts ...*Options) (image.Image, error) {
	data, err := readAllData(r)
	if err != nil {
		return nil, err
	}

	// Get a decoder from the pool.
	d := decoderPool.Get().(*decoder)

	d.reset()

	// Ensure the decoder is reset and returned to the pool when finished.
	defer func() {
		d.reset()
		decoderPool.Put(d)
	}()

	// Initialize options.
	d.toRGBA = false
	d.upsampleMethod = NearestNeighbor
	d.autoRotate = false
	d.scaleDenom = 1 // Default: no scaling

	if len(opts) > 0 && opts[0] != nil {
		d.upsampleMethod = opts[0].UpsampleMethod
		d.toRGBA = opts[0].ToRGBA
		d.autoRotate = opts[0].AutoRotate

		// Validate and set scaleDenom - must be 1, 2, 4, or 8
		scaleDenom := opts[0].ScaleDenom
		if scaleDenom <= 0 || scaleDenom == 1 {
			scaleDenom = 1
		} else if scaleDenom <= 2 {
			scaleDenom = 2
		} else if scaleDenom <= 4 {
			scaleDenom = 4
		} else {
			scaleDenom = 8
		}
		d.scaleDenom = scaleDenom
	}

	img, err := d.decode(data, false)
	if err != nil {
		return nil, err
	}

	return img, nil
}

// DecodeConfig returns the color model and dimensions of a JPEG image without decoding the entire image data.
// The dimensions returned are as stored in the file (SOF marker), ignoring any EXIF orientation tags.
func DecodeConfig(r io.Reader) (image.Config, error) {
	bufPtr := headerBufferPool.Get().(*[]byte)
	defer headerBufferPool.Put(bufPtr)
	buf := *bufPtr

	// Read a header-sized prefix; the SOF marker is in the header for nearly all images.
	n, err := io.ReadFull(r, buf)
	if err != nil && !errors.Is(err, io.ErrUnexpectedEOF) && !errors.Is(err, io.EOF) {
		return image.Config{}, err
	}

	if n == 0 {
		return image.Config{}, ErrNoJPEG
	}

	d := decoderPool.Get().(*decoder)

	d.resetForConfig()

	defer func() {
		d.resetForConfig()
		decoderPool.Put(d)
	}()

	// We disable autorotation parsing for DecodeConfig as we only need the raw dimensions from SOF.
	d.autoRotate = false
	d.scaleDenom = 1 // Always use full size for DecodeConfig

	// decode(configOnly) stops at SOF, so the buffered prefix is normally enough.
	_, decErr := d.decode(buf[:n], true)
	if decErr == nil {
		return d.config()
	}

	// The prefix was the whole file: the error is genuine.
	if n < len(buf) {
		return image.Config{}, decErr
	}

	// Rare: SOF lies past the prefix (very large APP segments). Read the rest and retry.
	remaining, err := io.ReadAll(r)
	if err != nil {
		return image.Config{}, err
	}

	data := make([]byte, n+len(remaining))
	copy(data, buf[:n])
	copy(data[n:], remaining)

	d.resetForConfig()
	d.autoRotate = false
	d.scaleDenom = 1

	if _, err := d.decode(data, true); err != nil {
		return image.Config{}, err
	}

	return d.config()
}

// config builds an image.Config from the decoded SOF state.
func (d *decoder) config() (image.Config, error) {
	var cm color.Model
	switch d.ncomp {
	case 1:
		cm = color.GrayModel
	case 3:
		if d.isRGB {
			cm = color.RGBAModel
		} else {
			cm = color.YCbCrModel
		}
	case 4:
		cm = color.CMYKModel
	default:
		return image.Config{}, ErrUnsupported
	}

	return image.Config{
		ColorModel: cm,
		Width:      d.width,
		Height:     d.height,
	}, nil
}

// init registers the JPEG format with the standard library's image package.
// This allows image.Decode to automatically recognize and decode JPEG files using this package.
func init() {
	decodeWrapper := func(r io.Reader) (image.Image, error) {
		return Decode(r)
	}

	image.RegisterFormat("jpeg", "\xff\xd8", decodeWrapper, DecodeConfig)
}
