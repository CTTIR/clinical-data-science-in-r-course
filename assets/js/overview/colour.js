// Choose the higher-contrast black or white foreground for an opaque sRGB hex colour.
// WCAG contrast: (lighter luminance + 0.05) / (darker luminance + 0.05).
export function readableText(hex) {
  const match = String(hex || "").match(/^#?([0-9a-f]{3}|[0-9a-f]{6})$/i);
  if (!match) return "#fff";
  let digits = match[1];
  if (digits.length === 3) digits = [...digits].map(c => c + c).join("");
  const linear = value => {
    const channel = value / 255;
    return channel <= 0.04045 ? channel / 12.92 : ((channel + 0.055) / 1.055) ** 2.4;
  };
  const channels = [0, 2, 4].map(i => linear(parseInt(digits.slice(i, i + 2), 16)));
  const luminance = channels[0] * 0.2126 + channels[1] * 0.7152 + channels[2] * 0.0722;
  const blackContrast = (luminance + 0.05) / 0.05;
  const whiteContrast = 1.05 / (luminance + 0.05);
  return blackContrast >= whiteContrast ? "#000" : "#fff";
}
