// Standalone feasibility probe, not linked into Carmen. Input: mono f32 at 11,025 Hz.
// Output: frame-major dB as f64, for the actual Rust onset detector.
import Foundation
import Metal

let shader = """
#include <metal_stdlib>
using namespace metal;
kernel void cqt(device const float *audio [[buffer(0)]],
                device const float2 *taps [[buffer(1)]],
                constant uint2 *ranges [[buffer(2)]],
                device float *db [[buffer(3)]],
                constant uint &count [[buffer(4)]],
                uint2 id [[threadgroup_position_in_grid]],
                uint lane [[thread_index_in_simdgroup]]) {
    uint2 r = ranges[id.x];
    uint start = 1433 + id.y * 386 - r.y / 2;
    float2 sum = 0;
    if (start + r.y <= count) {
        for (uint i = lane; i < r.y; i += 32)
            sum += audio[start + i] * taps[r.x + i];
    }
    sum = simd_sum(sum);
    if (lane == 0) db[id.y * 88 + id.x] = 20 * log10(max(length(sum), 1e-6f));
}
"""

func now() -> Double { Double(DispatchTime.now().uptimeNanoseconds) / 1e6 }
let input = FileHandle.standardInput.readDataToEndOfFile()
var count = UInt32(input.count / 4)
precondition(count >= 2866)
let frames = (Int(count) - 1433) / 386 + 1
let setup = now()
guard let device = MTLCreateSystemDefaultDevice() else { fatalError("No Metal device") }
let library = try device.makeLibrary(source: shader, options: nil)
let pipeline = try device.makeComputePipelineState(function: library.makeFunction(name: "cqt")!)
precondition(pipeline.threadExecutionWidth == 32)
let queue = device.makeCommandQueue()!
let setupMs = now() - setup

func project() -> ([Double], Double) {
    let rate = 11025.0
    var ranges = [SIMD2<UInt32>]()
    var taps = [SIMD2<Float>]()
    taps.reserveCapacity(150_000)
    for midi in 21...108 {
        let hz = 440 * pow(2, Double(midi - 69) / 12)
        let n = Int(max(0.040 * rate, min(0.260 * rate, (28 * rate / hz).rounded())))
        ranges.append(SIMD2(UInt32(taps.count), UInt32(n)))
        let step = 2 * Double.pi * hz / rate
        let dc = cos(step), ds = sin(step)
        var c = 1.0, s = 0.0
        for i in 0..<n {
            // Periodic Hann sums to n/2. Normalize before packing float2.
            let w = (1 - cos(2 * Double.pi * Double(i) / Double(n))) * 2 / Double(n)
            taps.append(SIMD2(Float(w * c), Float(-w * s)))
            (c, s) = (c * dc - s * ds, s * dc + c * ds)
        }
    }
    let samples = input.withUnsafeBytes {
        device.makeBuffer(bytes: $0.baseAddress!, length: $0.count, options: .storageModeShared)!
    }
    let weights = device.makeBuffer(bytes: taps, length: taps.count * 8, options: .storageModeShared)!
    let output = device.makeBuffer(length: frames * 88 * 4, options: .storageModeShared)!
    let command = queue.makeCommandBuffer()!
    let encoder = command.makeComputeCommandEncoder()!
    encoder.setComputePipelineState(pipeline)
    encoder.setBuffer(samples, offset: 0, index: 0)
    encoder.setBuffer(weights, offset: 0, index: 1)
    encoder.setBytes(ranges, length: ranges.count * 8, index: 2)
    encoder.setBuffer(output, offset: 0, index: 3)
    encoder.setBytes(&count, length: 4, index: 4)
    encoder.dispatchThreadgroups(MTLSize(width: 88, height: frames, depth: 1),
                                threadsPerThreadgroup: MTLSize(width: 32, height: 1, depth: 1))
    encoder.endEncoding()
    command.commit()
    command.waitUntilCompleted()
    precondition(command.status == .completed)
    let values = output.contents().assumingMemoryBound(to: Float.self)
    return (UnsafeBufferPointer(start: values, count: frames * 88).map(Double.init),
            (command.gpuEndTime - command.gpuStartTime) * 1000)
}

var results = [Double](), totals = [Double](), kernels = [Double]()
for _ in 0...5 {
    let start = now()
    let (db, kernelMs) = autoreleasepool { project() }
    results = db
    totals.append(now() - start)
    kernels.append(kernelMs)
}
let report = String(format: "%@: setup %.3f ms, first %.3f ms, warm %.3f ms (GPU %.3f ms)\n",
                    device.name, setupMs, totals[0], totals.dropFirst().sorted()[2],
                    kernels.dropFirst().sorted()[2])
FileHandle.standardError.write(Data(report.utf8))
results.withUnsafeBytes { FileHandle.standardOutput.write(Data($0)) }
