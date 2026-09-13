package tuxcalculator.desktop;

import tuxcalculator.api.TuxCalculator;

import java.awt.*;
import java.util.Map;
import java.util.Optional;

public class DesktopColors {

    public static ColorScheme LIGHT_TERM = new ColorScheme(Map.of(
            TuxCalculator.HighlightType.NUMBER,    new Style(Style.FLAG_NONE, Optional.of(new Color(0x0000FF))),
            TuxCalculator.HighlightType.GLOBAL,    new Style(Style.FLAG_OBLIQUE),
            TuxCalculator.HighlightType.OPERATOR,  new Style(Style.FLAG_BOLD, Optional.of(new Color(0x008000))),
            TuxCalculator.HighlightType.REFERENCE, new Style(Style.FLAG_BOLD, Optional.of(new Color(0x006666))),
            TuxCalculator.HighlightType.SPECIAL,   new Style(Style.FLAG_NONE, Optional.of(new Color(0x8600E6))),
            TuxCalculator.HighlightType.ERROR,     new Style(Style.FLAG_NONE, Optional.of(new Color(0xFF2A26))),
            TuxCalculator.HighlightType.COMMAND,   new Style(Style.FLAG_NONE, Optional.of(new Color(0x000080))),
            TuxCalculator.HighlightType.CONSTRUCT, new Style(Style.FLAG_NONE, Optional.of(new Color(0x660E7A))),
            TuxCalculator.HighlightType.COMMENT,   new Style(Style.FLAG_NONE, Optional.of(new Color(0x808080)))
    ));

    public static ColorScheme LIGHT_RESULT = new ColorScheme(Map.of(
            TuxCalculator.HighlightType.PLAIN,     new Style(Style.FLAG_BOLD),
            TuxCalculator.HighlightType.ERROR,     new Style(Style.FLAG_BOLD, Optional.of(new Color(0xCC0000)))
    ));

    public static ColorScheme DARK_TERM = new ColorScheme(Map.of(
            TuxCalculator.HighlightType.NUMBER,    new Style(Style.FLAG_NONE, Optional.of(new Color(0xAFFFFF))),
            TuxCalculator.HighlightType.GLOBAL,    new Style(Style.FLAG_OBLIQUE),
            TuxCalculator.HighlightType.OPERATOR,  new Style(Style.FLAG_NONE, Optional.of(new Color(0x00FF00))),
            TuxCalculator.HighlightType.REFERENCE, new Style(Style.FLAG_NONE, Optional.of(new Color(0xD7D701))),
            TuxCalculator.HighlightType.SPECIAL,   new Style(Style.FLAG_NONE, Optional.of(new Color(0xFF00FF))),
            TuxCalculator.HighlightType.ERROR,     new Style(Style.FLAG_NONE, Optional.of(new Color(0xFF5F5F))),
            TuxCalculator.HighlightType.COMMAND,   new Style(Style.FLAG_NONE, Optional.of(new Color(0xFFAF00))),
            TuxCalculator.HighlightType.CONSTRUCT, new Style(Style.FLAG_NONE, Optional.of(new Color(0xFAAFFF))),
            TuxCalculator.HighlightType.COMMENT,   new Style(Style.FLAG_NONE, Optional.of(new Color(0x949494)))
    ));

    public static ColorScheme DARK_RESULT = new ColorScheme(Map.of(
            TuxCalculator.HighlightType.PLAIN,     new Style(Style.FLAG_BOLD),
            TuxCalculator.HighlightType.ERROR,     new Style(Style.FLAG_BOLD, Optional.of(new Color(0xEF2929)))
    ));

    public record Style(byte flags, Optional<Color> color) {

        public Style(byte flags) {
            this(flags, Optional.empty());
        }

        public static final byte FLAG_NONE          = 0b00000000;
        public static final byte FLAG_BOLD          = 0b00000001;
        public static final byte FLAG_SEMIBOLD      = 0b00000010;
        public static final byte FLAG_OBLIQUE       = 0b00000100;
        public static final byte FLAG_UNDERLINE     = 0b00001000;
        public static final byte FLAG_STRIKETHROUGH = 0b00010000;
    }

    public record ColorScheme(Map<TuxCalculator.HighlightType, Style> styles) {

        public ColorScheme(Map<TuxCalculator.HighlightType, Style> styles) {
            this.styles = Map.copyOf(styles);
        }

        public Optional<Style> get(TuxCalculator.HighlightType type) {
            return Optional.ofNullable(this.styles.get(type)).or(() -> Optional.ofNullable(this.styles.get(TuxCalculator.HighlightType.PLAIN)));
        }
    }
}
