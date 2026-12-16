/* Generates the FortOffice macOS app icon (1024x1024 PNG) at build time using
 * FortUI's built-in theme palettes (Fluent 2 default, or Classic Windows 95)
 * and the 'document' icon geometry — zero binary assets stored in git. */
#include <CoreFoundation/CoreFoundation.h>
#include <CoreGraphics/CoreGraphics.h>
#include <ImageIO/ImageIO.h>
#include <stdio.h>
#include <string.h>

static void add_round_rect(CGContextRef ctx, CGRect r, CGFloat rad) {
    CGPathRef p = CGPathCreateWithRoundedRect(r, rad, rad, NULL);
    CGContextAddPath(ctx, p);
    CGPathRelease(p);
}

static void draw_fluent(CGContextRef ctx, CGFloat s) {
    /* macOS Big Sur+ squircle inset (824/1024, radius 185/1024) */
    CGFloat pad = s * (100.0 / 1024.0);
    CGRect tile = CGRectMake(pad, pad, s - 2.0 * pad, s - 2.0 * pad);
    CGFloat rad = s * (185.0 / 1024.0);

    /* Soft macOS icon drop shadow */
    CGContextSaveGState(ctx);
    CGFloat shadow_rgba[4] = {0.0, 0.0, 0.0, 0.28};
    CGColorSpaceRef cs = CGColorSpaceCreateDeviceRGB();
    CGColorRef sc = CGColorCreate(cs, shadow_rgba);
    CGContextSetShadowWithColor(ctx, CGSizeMake(0, -s * 0.018), s * 0.032, sc);
    add_round_rect(ctx, tile, rad);
    CGContextSetRGBFillColor(ctx, 0.059, 0.424, 0.741, 1.0); /* #0F6CBD Fluent primary */
    CGContextFillPath(ctx);
    CGColorRelease(sc);
    CGContextRestoreGState(ctx);

    /* Clipped Fluent 2 blue gradient (#1884D8 -> #0F6CBD -> #0C3B5E) */
    CGContextSaveGState(ctx);
    add_round_rect(ctx, tile, rad);
    CGContextClip(ctx);
    CGFloat comps[12] = {
        0.130, 0.545, 0.875, 1.0,  /* top highlight */
        0.059, 0.424, 0.741, 1.0,  /* #0F6CBD Fluent primary */
        0.047, 0.231, 0.369, 1.0   /* #0C3B5E Fluent caption navy */
    };
    CGFloat locs[3] = {0.0, 0.48, 1.0};
    CGGradientRef grad = CGGradientCreateWithColorComponents(cs, comps, locs, 3);
    CGContextDrawLinearGradient(ctx, grad, CGPointMake(s * 0.5, CGRectGetMaxY(tile)),
        CGPointMake(s * 0.5, CGRectGetMinY(tile)), 0);
    CGGradientRelease(grad);

    /* Subtle Fluent acrylic top rim highlight */
    add_round_rect(ctx, CGRectInset(tile, s * 0.004, s * 0.004), rad - s * 0.004);
    CGContextSetRGBStrokeColor(ctx, 1.0, 1.0, 1.0, 0.22);
    CGContextSetLineWidth(ctx, s * 0.008);
    CGContextStrokePath(ctx);
    CGContextRestoreGState(ctx);

    /* White document page with folded dog-ear corner (matching 'document' icon) */
    CGFloat pw = s * 0.46, ph = s * 0.56;
    CGFloat px = (s - pw) * 0.5, py = (s - ph) * 0.5;
    CGFloat fold = s * 0.135;
    CGFloat prad = s * 0.028;

    CGMutablePathRef page = CGPathCreateMutable();
    CGPathMoveToPoint(page, NULL, px + prad, py);
    CGPathAddLineToPoint(page, NULL, px + pw - prad, py);
    CGPathAddArcToPoint(page, NULL, px + pw, py, px + pw, py + prad, prad);
    CGPathAddLineToPoint(page, NULL, px + pw, py + ph - fold);
    CGPathAddLineToPoint(page, NULL, px + pw - fold, py + ph);
    CGPathAddLineToPoint(page, NULL, px + prad, py + ph);
    CGPathAddArcToPoint(page, NULL, px, py + ph, px, py + ph - prad, prad);
    CGPathAddLineToPoint(page, NULL, px, py + prad);
    CGPathAddArcToPoint(page, NULL, px, py, px + prad, py, prad);
    CGPathCloseSubpath(page);

    CGContextSaveGState(ctx);
    CGFloat ps_rgba[4] = {0.02, 0.10, 0.20, 0.30};
    CGColorRef psc = CGColorCreate(cs, ps_rgba);
    CGContextSetShadowWithColor(ctx, CGSizeMake(0, -s * 0.014), s * 0.026, psc);
    CGContextAddPath(ctx, page);
    CGContextSetRGBFillColor(ctx, 1.0, 1.0, 1.0, 1.0);
    CGContextFillPath(ctx);
    CGColorRelease(psc);
    CGContextRestoreGState(ctx);
    CGPathRelease(page);

    /* Folded dog-ear triangle (#D6E8F8 Fluent tint) */
    CGMutablePathRef ear = CGPathCreateMutable();
    CGPathMoveToPoint(ear, NULL, px + pw - fold, py + ph);
    CGPathAddLineToPoint(ear, NULL, px + pw - fold, py + ph - fold + s * 0.018);
    CGPathAddArcToPoint(ear, NULL, px + pw - fold, py + ph - fold,
        px + pw - fold + s * 0.018, py + ph - fold, s * 0.018);
    CGPathAddLineToPoint(ear, NULL, px + pw, py + ph - fold);
    CGPathCloseSubpath(ear);
    CGContextAddPath(ctx, ear);
    CGContextSetRGBFillColor(ctx, 0.78, 0.89, 0.98, 1.0);
    CGContextFillPath(ctx);
    CGPathRelease(ear);

    /* Document lines: Fluent primary heading bar + crisp neutral body lines */
    CGFloat lx = px + pw * 0.16;
    CGFloat lw = pw * 0.68;
    CGFloat lh = s * 0.028;
    CGFloat lr = lh * 0.5;

    /* Heading bar (#0F6CBD) */
    add_round_rect(ctx, CGRectMake(lx, py + ph * 0.67, lw * 0.62, lh * 1.15), lr);
    CGContextSetRGBFillColor(ctx, 0.059, 0.424, 0.741, 1.0);
    CGContextFillPath(ctx);

    /* Body lines (#616161 / #9A9A9A Fluent neutral) */
    CGFloat widths[4] = {1.0, 0.92, 0.96, 0.64};
    CGFloat ys[4] = {0.53, 0.42, 0.31, 0.20};
    for (int i = 0; i < 4; ++i) {
        add_round_rect(ctx, CGRectMake(lx, py + ph * ys[i], lw * widths[i], lh), lr);
        CGContextSetRGBFillColor(ctx, 0.46, 0.52, 0.58, 0.85);
        CGContextFillPath(ctx);
    }

    CGColorSpaceRelease(cs);
}

static void draw_classic(CGContextRef ctx, CGFloat s) {
    /* Windows 95 / Chicago95 style: #C0C0C0 beveled window with #000080 caption */
    CGFloat pad = s * (100.0 / 1024.0);
    CGRect tile = CGRectMake(pad, pad, s - 2.0 * pad, s - 2.0 * pad);
    CGFloat bw = s * 0.024;
    CGContextSetRGBFillColor(ctx, 0.753, 0.753, 0.753, 1.0);
    CGContextFillRect(ctx, tile);
    /* Top/left white highlight, bottom/right dark shadow */
    CGContextSetRGBFillColor(ctx, 1.0, 1.0, 1.0, 1.0);
    CGContextFillRect(ctx, CGRectMake(tile.origin.x, CGRectGetMaxY(tile) - bw, tile.size.width, bw));
    CGContextFillRect(ctx, CGRectMake(tile.origin.x, tile.origin.y, bw, tile.size.height));
    CGContextSetRGBFillColor(ctx, 0.25, 0.25, 0.25, 1.0);
    CGContextFillRect(ctx, CGRectMake(tile.origin.x, tile.origin.y, tile.size.width, bw));
    CGContextFillRect(ctx, CGRectMake(CGRectGetMaxX(tile) - bw, tile.origin.y, bw, tile.size.height));
    /* Classic #000080 navy title bar */
    CGFloat bar_h = s * 0.11;
    CGContextSetRGBFillColor(ctx, 0.0, 0.0, 0.502, 1.0);
    CGContextFillRect(ctx, CGRectMake(tile.origin.x + 2 * bw, CGRectGetMaxY(tile) - 2 * bw - bar_h,
        tile.size.width - 4 * bw, bar_h));
    /* Crisp white page with black 1px border & text lines */
    CGRect page = CGRectMake(s * 0.28, s * 0.18, s * 0.44, s * 0.50);
    CGContextSetRGBFillColor(ctx, 1.0, 1.0, 1.0, 1.0);
    CGContextFillRect(ctx, page);
    CGContextSetRGBStrokeColor(ctx, 0.0, 0.0, 0.0, 1.0);
    CGContextSetLineWidth(ctx, s * 0.016);
    CGContextStrokeRect(ctx, page);
    CGContextSetRGBFillColor(ctx, 0.0, 0.0, 0.502, 1.0);
    CGContextFillRect(ctx, CGRectMake(page.origin.x + s * 0.06, page.origin.y + s * 0.37, s * 0.22, s * 0.032));
    CGContextSetRGBFillColor(ctx, 0.15, 0.15, 0.15, 1.0);
    for (int i = 0; i < 4; ++i) {
        CGFloat w = (i == 3) ? s * 0.20 : s * 0.32;
        CGContextFillRect(ctx, CGRectMake(page.origin.x + s * 0.06, page.origin.y + s * (0.28 - 0.07 * i), w, s * 0.024));
    }
}

int main(int argc, char **argv) {
    if (argc < 2) { fprintf(stderr, "usage: make_icon OUT.png [fluent|classic]\n"); return 2; }
    int classic = (argc >= 3 && strcmp(argv[2], "classic") == 0);
    const size_t size = 1024;
    CGColorSpaceRef cs = CGColorSpaceCreateDeviceRGB();
    CGContextRef ctx = CGBitmapContextCreate(NULL, size, size, 8, size * 4, cs,
        kCGImageAlphaPremultipliedLast);
    if (classic) draw_classic(ctx, (CGFloat)size);
    else draw_fluent(ctx, (CGFloat)size);
    CGImageRef img = CGBitmapContextCreateImage(ctx);
    CFStringRef path = CFStringCreateWithCString(NULL, argv[1], kCFStringEncodingUTF8);
    CFURLRef url = CFURLCreateWithFileSystemPath(NULL, path, kCFURLPOSIXPathStyle, false);
    CGImageDestinationRef dst = CGImageDestinationCreateWithURL(url, CFSTR("public.png"), 1, NULL);
    CGImageDestinationAddImage(dst, img, NULL);
    bool ok = CGImageDestinationFinalize(dst);
    CFRelease(dst); CFRelease(url); CFRelease(path);
    CGImageRelease(img); CGContextRelease(ctx); CGColorSpaceRelease(cs);
    return ok ? 0 : 1;
}
