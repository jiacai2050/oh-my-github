import AppKit
import CoreGraphics
import UniformTypeIdentifiers

func renderMasterIcon() -> CGImage {
    let size: CGFloat = 1024
    let colorSpace = CGColorSpaceCreateDeviceRGB()
    let bitmapInfo = CGImageAlphaInfo.premultipliedLast.rawValue
    guard let ctx = CGContext(data: nil, width: Int(size), height: Int(size), bitsPerComponent: 8, bytesPerRow: 0, space: colorSpace, bitmapInfo: bitmapInfo) else {
        fatalError("Failed to create CGContext")
    }

    ctx.setAllowsAntialiasing(true)
    ctx.setShouldAntialias(true)

    // 1. Apple-standard macOS Squircle (824x824 centered inside 1024x1024)
    let squircleRect = CGRect(x: 100, y: 100, width: 824, height: 824)
    let cornerRadius: CGFloat = 185

    // Outer Drop Shadow
    ctx.saveGState()
    ctx.setShadow(offset: CGSize(width: 0, height: -22), blur: 34, color: NSColor.black.withAlphaComponent(0.40).cgColor)
    let squirclePath = CGPath(roundedRect: squircleRect, cornerWidth: cornerRadius, cornerHeight: cornerRadius, transform: nil)
    ctx.addPath(squirclePath)
    ctx.setFillColor(NSColor(red: 0.05, green: 0.06, blue: 0.09, alpha: 1.0).cgColor)
    ctx.fillPath()
    ctx.restoreGState()

    // Clip to Squircle
    ctx.saveGState()
    ctx.addPath(squirclePath)
    ctx.clip()

    // Background Gradient (Deep Space Charcoal to Dark Indigo)
    let bgColors = [
        NSColor(red: 0.12, green: 0.14, blue: 0.22, alpha: 1.0).cgColor,
        NSColor(red: 0.04, green: 0.05, blue: 0.08, alpha: 1.0).cgColor
    ] as CFArray
    let bgGradient = CGGradient(colorsSpace: colorSpace, colors: bgColors, locations: [0.0, 1.0])!
    ctx.drawLinearGradient(bgGradient, start: CGPoint(x: 512, y: 924), end: CGPoint(x: 512, y: 100), options: [])

    // Ambient Purple Glow
    ctx.saveGState()
    let glowColors = [
        NSColor(red: 0.45, green: 0.25, blue: 0.85, alpha: 0.35).cgColor,
        NSColor(red: 0.0, green: 0.0, blue: 0.0, alpha: 0.0).cgColor
    ] as CFArray
    let glowGrad = CGGradient(colorsSpace: colorSpace, colors: glowColors, locations: [0.0, 1.0])!
    ctx.drawRadialGradient(glowGrad, startCenter: CGPoint(x: 512, y: 540), startRadius: 0, endCenter: CGPoint(x: 512, y: 540), endRadius: 400, options: [])
    ctx.restoreGState()

    // 2. Git Branch / Pull Network Motif
    // Main trunk line (vertical)
    ctx.saveGState()
    ctx.setStrokeColor(NSColor(red: 0.35, green: 0.65, blue: 1.0, alpha: 0.9).cgColor)
    ctx.setLineWidth(14)
    ctx.setLineCap(.round)

    // Trunk path: (380, 260) to (380, 760)
    ctx.move(to: CGPoint(x: 380, y: 260))
    ctx.addLine(to: CGPoint(x: 380, y: 760))
    ctx.strokePath()

    // Branch path: curving from (380, 420) to (640, 560) up to (640, 760)
    let branchPath = CGMutablePath()
    branchPath.move(to: CGPoint(x: 380, y: 420))
    branchPath.addCurve(to: CGPoint(x: 640, y: 580),
                        control1: CGPoint(x: 380, y: 500),
                        control2: CGPoint(x: 640, y: 490))
    branchPath.addLine(to: CGPoint(x: 640, y: 760))

    ctx.setStrokeColor(NSColor(red: 0.65, green: 0.40, blue: 1.0, alpha: 0.95).cgColor)
    ctx.addPath(branchPath)
    ctx.strokePath()
    ctx.restoreGState()

    // 3. Node Commit Dots
    func drawCommitNode(at point: CGPoint, color: NSColor, radius: CGFloat = 34) {
        ctx.saveGState()
        ctx.setShadow(offset: .zero, blur: 24, color: color.withAlphaComponent(0.8).cgColor)
        // Outer halo
        ctx.addArc(center: point, radius: radius, startAngle: 0, endAngle: .pi * 2, clockwise: false)
        ctx.setFillColor(color.cgColor)
        ctx.fillPath()
        // White center core
        ctx.addArc(center: point, radius: radius * 0.45, startAngle: 0, endAngle: .pi * 2, clockwise: false)
        ctx.setFillColor(NSColor.white.cgColor)
        ctx.fillPath()
        ctx.restoreGState()
    }

    let cyan = NSColor(red: 0.30, green: 0.85, blue: 1.0, alpha: 1.0)
    let purple = NSColor(red: 0.75, green: 0.45, blue: 1.0, alpha: 1.0)
    let emerald = NSColor(red: 0.35, green: 0.90, blue: 0.60, alpha: 1.0)

    drawCommitNode(at: CGPoint(x: 380, y: 280), color: cyan)
    drawCommitNode(at: CGPoint(x: 380, y: 420), color: cyan)
    drawCommitNode(at: CGPoint(x: 380, y: 740), color: emerald)
    drawCommitNode(at: CGPoint(x: 640, y: 580), color: purple)
    drawCommitNode(at: CGPoint(x: 640, y: 740), color: purple)

    // Inner subtle highlight border
    ctx.saveGState()
    let innerBevelPath = CGPath(roundedRect: squircleRect.insetBy(dx: 1.5, dy: 1.5), cornerWidth: cornerRadius - 1.5, cornerHeight: cornerRadius - 1.5, transform: nil)
    ctx.addPath(innerBevelPath)
    ctx.setStrokeColor(NSColor.white.withAlphaComponent(0.20).cgColor)
    ctx.setLineWidth(3)
    ctx.strokePath()
    ctx.restoreGState()

    ctx.restoreGState() // Close squircle clip
    return ctx.makeImage()!
}

func savePNG(image: CGImage, to url: URL, targetSize: Int) {
    let rep = NSBitmapImageRep(cgImage: image)
    let resized = NSImage(size: NSSize(width: targetSize, height: targetSize))
    resized.lockFocus()
    NSGraphicsContext.current?.imageInterpolation = .high
    rep.draw(in: NSRect(x: 0, y: 0, width: targetSize, height: targetSize))
    resized.unlockFocus()

    guard let tiff = resized.tiffRepresentation,
          let resizedRep = NSBitmapImageRep(data: tiff),
          let pngData = resizedRep.representation(using: .png, properties: [:]) else {
        fatalError("Failed to convert to PNG")
    }
    try! pngData.write(to: url)
}

let fm = FileManager.default
let scriptDir = URL(fileURLWithPath: CommandLine.arguments[0]).deletingLastPathComponent()
let rootDir = scriptDir.deletingLastPathComponent()
let iconsetDir = rootDir.appendingPathComponent("AppIcon.iconset")
let resourcesDir = rootDir.appendingPathComponent("resources")
let icnsPath = resourcesDir.appendingPathComponent("AppIcon.icns")

try? fm.createDirectory(at: iconsetDir, withIntermediateDirectories: true)
try? fm.createDirectory(at: resourcesDir, withIntermediateDirectories: true)

print("==> Generating 1024x1024 Master Icon for OhMyGithub...")
let master = renderMasterIcon()

let specs: [(String, Int)] = [
    ("icon_16x16.png", 16),
    ("icon_16x16@2x.png", 32),
    ("icon_32x32.png", 32),
    ("icon_32x32@2x.png", 64),
    ("icon_128x128.png", 128),
    ("icon_128x128@2x.png", 256),
    ("icon_256x256.png", 256),
    ("icon_256x256@2x.png", 512),
    ("icon_512x512.png", 512),
    ("icon_512x512@2x.png", 1024),
]

for (name, size) in specs {
    let fileUrl = iconsetDir.appendingPathComponent(name)
    savePNG(image: master, to: fileUrl, targetSize: size)
}

print("==> Running iconutil to generate AppIcon.icns...")
let process = Process()
process.executableURL = URL(fileURLWithPath: "/usr/bin/iconutil")
process.arguments = ["-c", "icns", iconsetDir.path, "-o", icnsPath.path]
try! process.run()
process.waitUntilExit()

if process.terminationStatus == 0 {
    print("==> Success! Created: \(icnsPath.path)")
    try? fm.removeItem(at: iconsetDir)
} else {
    fatalError("iconutil failed with code \(process.terminationStatus)")
}
