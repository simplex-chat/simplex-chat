import AppKit
import UniformTypeIdentifiers

func fail(_ message: String) -> Never {
  print("error: \(message)")
  exit(1)
}

let arguments = CommandLine.arguments
guard arguments.count == 3 else { fail("usage: swift scripts/ci/macos-copy-image.swift <image> <tiff>") }
guard let source = CGImageSourceCreateWithURL(URL(fileURLWithPath: arguments[1]) as CFURL, nil),
  let image = CGImageSourceCreateImageAtIndex(source, 0, nil)
else { fail("\(arguments[1]) is not decoded") }
let tiff = NSMutableData()
guard let destination = CGImageDestinationCreateWithData(tiff as CFMutableData, UTType.tiff.identifier as CFString, 1, nil) else { fail("no TIFF encoder") }
CGImageDestinationAddImage(destination, image, nil)
guard CGImageDestinationFinalize(destination) else { fail("\(arguments[1]) is not encoded as TIFF") }
try tiff.write(to: URL(fileURLWithPath: arguments[2]))
let legacyTiff = NSPasteboard.PasteboardType("NeXT TIFF v4.0 pasteboard type")
NSPasteboard.general.declareTypes([legacyTiff], owner: nil)
guard NSPasteboard.general.setData(tiff as Data, forType: legacyTiff) else { fail("the TIFF is not on the pasteboard") }
print("pasteboard types: \(NSPasteboard.general.types?.map(\.rawValue) ?? [])")
