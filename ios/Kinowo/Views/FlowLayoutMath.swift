#if canImport(CoreGraphics)
import CoreGraphics

enum FlowLayoutMath {
    struct Result {
        let positions: [CGPoint]
        let totalSize: CGSize
    }

    static func layout(
        sizes: [CGSize],
        maxWidth: CGFloat,
        spacing: CGFloat,
        lineSpacing: CGFloat
    ) -> Result {
        var positions: [CGPoint] = []
        positions.reserveCapacity(sizes.count)
        var yPosition: CGFloat = 0
        var lineHeight: CGFloat = 0
        var maxLineWidth: CGFloat = 0
        var xPosition: CGFloat = 0

        for size in sizes {
            let width = size.width.rounded(.up)
            let height = size.height.rounded(.up)
            if xPosition > 0, xPosition + width > maxWidth {
                maxLineWidth = max(maxLineWidth, xPosition - spacing)
                xPosition = 0
                yPosition += lineHeight + lineSpacing
                lineHeight = 0
            }
            positions.append(CGPoint(x: xPosition, y: yPosition))
            xPosition += width + spacing
            lineHeight = max(lineHeight, height)
        }
        maxLineWidth = max(maxLineWidth, xPosition - spacing)
        let totalHeight = yPosition + lineHeight
        let width = maxWidth.isFinite ? min(maxWidth, max(maxLineWidth, 0)) : max(maxLineWidth, 0)
        return Result(positions: positions, totalSize: CGSize(width: max(0, width), height: max(0, totalHeight)))
    }
}
#endif
