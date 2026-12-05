package tuxcalculator.desktop;

import org.gnome.gdk.Keyval;
import org.gnome.gdk.ModifierType;
import org.gnome.gdk.Rectangle;
import org.gnome.gtk.*;
import org.gnome.pango.Style;
import org.gnome.pango.Underline;
import org.gnome.pango.Weight;
import org.jetbrains.annotations.Nullable;
import tuxcalculator.api.TuxCalculator;

import java.io.IOException;
import java.io.InputStream;
import java.lang.reflect.Method;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.text.ParseException;
import java.util.*;
import java.util.concurrent.Callable;
import java.util.function.Consumer;

public class GtkFrontend extends GraphicalFrontend {

    private TextView in;
    private TextView out;
    private ScrolledWindow scrollPane;

    private TextTag outTag;
    private TextTag outTagError;
    private Map<TuxCalculator.HighlightType, TextTag> inputHighlightTags = Map.of();
    private Map<TuxCalculator.HighlightType, TextTag> outputHighlightTags = Map.of();

    private final List<TextTagKey> textTags = new ArrayList<>();
    
    @Override
    public void init() {
        if (!Gtk.isInitialized()) Gtk.init(new String[]{});
    }

    @Override
    public void showError(String err) {
        TextBuffer buffer = new TextBuffer();
        buffer.setText(err);
        
        Dialog dialog = new Dialog();
        dialog.setTitle("TuxCalculator - Error");
        dialog.add(new Label(err));
        dialog.addButton(Stock.CLOSE, ResponseType.CLOSE);
    
        dialog.showAll();
        dialog.run();
        dialog.hide();
    }

    @Override
    public void run(TuxCalculator calc, CalculatorHistory history, Consumer<Callable<Void>> executor) throws IOException {
        super.run(calc, history, executor);
        
        try (InputStream in = GtkFrontend.class.getResourceAsStream("/tuxcalculator/desktop/gtk_window.xml")) {
            if (in == null) throw new IOException("GTK window definition not found");
            String windowDef = StandardCharsets.UTF_8.decode(ByteBuffer.wrap(in.readAllBytes())).toString();
            
            Builder builder = new Builder();
            builder.addFromString(windowDef);
            
            Window window = (Window) builder.getObject("tux_window");
            window.setTitle(Main.windowTitle());
            window.connect((Widget.Hide) widget -> this.exit());
            
            this.in = (TextView) builder.getObject("tux_term_input");
            this.out = (TextView) builder.getObject("tux_term_output");
            Button enter = (Button) builder.getObject("tux_term_enter");
            this.scrollPane = (ScrolledWindow) builder.getObject("tux_term_scroll");

            TextTagTable inTable = new TextTagTable();
            this.in.setBuffer(new TextBuffer(inTable));

            TextTagTable outTable = new TextTagTable();
            this.out.setBuffer(new TextBuffer(outTable));

            boolean dark = isDarkTheme();
            this.outTag = this.createTextTag(outTable, dark ? DesktopColors.DARK_RESULT : DesktopColors.LIGHT_RESULT, TuxCalculator.HighlightType.PLAIN).orElse(new TextTag());
            this.outTag.setJustify(Justification.RIGHT);
            this.outTagError = this.createTextTag(outTable, dark ? DesktopColors.DARK_RESULT : DesktopColors.LIGHT_RESULT, TuxCalculator.HighlightType.ERROR).orElse(new TextTag());
            this.outTagError.setJustify(Justification.RIGHT);
            this.inputHighlightTags = this.createHighlightTags(inTable, dark);
            this.outputHighlightTags = this.createHighlightTags(outTable, dark);

            this.in.connect((Widget.KeyPressEvent) (widget, eventKey) -> {
                if ((eventKey.getKeyval() == Keyval.Return || eventKey.getKeyval().toString().toLowerCase(Locale.ROOT).contains("kp_enter")) && !eventKey.getState().contains(ModifierType.ALT_MASK)) {
                    this.perform(Action.SUBMIT);
                    return true;
                } else if (eventKey.getKeyval() == Keyval.Up || eventKey.getKeyval().toString().toLowerCase(Locale.ROOT).contains("kp_up")) {
                    this.perform(Action.INCR_HIST);
                    return true;
                } else if (eventKey.getKeyval() == Keyval.Down || eventKey.getKeyval().toString().toLowerCase(Locale.ROOT).contains("kp_down")) {
                    this.perform(Action.DECR_HIST);
                    return true;
                } else if (eventKey.getKeyval() == Keyval.Tab) {
                    this.perform(Action.TAB_FORWARD);
                    return true;
                } else if (eventKey.getKeyval() == Keyval.BackTab) {
                    this.perform(Action.TAB_BACKWARD);
                    return true;
                } else {
                    if (eventKey.getKeyval().toUnicode() != 0) this.perform(Action.STOP_TAB);
                    return false;
                }
            });
            this.in.getBuffer().connect((TextBuffer.Changed) buffer -> this.perform(Action.HIGHLIGHT_INPUT));

            enter.connect((Button.Clicked) button -> this.perform(Action.SUBMIT));
            this.out.connect((Widget.SizeAllocate) (widget, rectangle) -> this.scrollPane.getVAdjustment().setValue(this.scrollPane.getVAdjustment().getUpper()));
            this.out.connect((Widget.MotionNotifyEvent) (source, event) -> {
                int x = this.out.convertWindowToBufferCoordsX(TextWindowType.TEXT, (int) event.getX());
                int y = this.out.convertWindowToBufferCoordsY(TextWindowType.TEXT, (int) event.getY());
                TextIter iter = this.out.getIterAtLocation(x, y);
                
                // Check that the cursor is actually roughly in the iters bounds.
                // If no text is hovered, we'll just get the closest iter but don't want to show a tooltip then.
                Rectangle bounds = this.out.getLocation(iter);
                if (bounds.getX() - 3 > x || bounds.getX() + bounds.getWidth() + 3 < x || bounds.getY() - 3 > y || bounds.getY() + bounds.getHeight() + 3 < y) {
                    this.out.setTooltipText("");
                    return false;
                }
                
                int cursor = iter.getOffset();
                String tooltip = null;
                for (TextTagKey key : this.textTags) {
                    if (key.start < cursor && key.end > cursor) {
                        tooltip = key.tooltip();
                    }
                }
                this.out.setTooltipText(tooltip == null ? "" : tooltip);
                return false;
            });
            
            this.grabInputFocus();
            window.showAll();
            window.present();
            Gtk.main();
        } catch (ParseException e) {
            throw new IOException(e);
        }
    }

    @Override
    public void exit() {
        Gtk.mainQuit();
        super.exit();
    }

    @Override
    protected boolean supportsHighlighting() {
        return true;
    }

    @Override
    protected String getCurrentText() {
        return this.in.getBuffer().getText();
    }

    @Override
    protected void setCurrentText(String text) {
        this.in.getBuffer().setText(text);
    }

    @Override
    protected void applyInputHighlighting(List<TuxCalculator.HighlightPart> highlightedText) {
        int off = 0;
        this.in.getBuffer().removeAllTags(this.in.getBuffer().getIterStart(), this.in.getBuffer().getIterEnd());
        for (TuxCalculator.HighlightPart part : highlightedText) {
            TextTag tag = this.inputHighlightTags.getOrDefault(part.type(), null);
            if (tag != null) {
                this.in.getBuffer().applyTag(tag, this.in.getBuffer().getIter(off), this.in.getBuffer().getIter(off + (int) part.content().codePoints().count()));
            }
            off += (int) part.content().codePoints().count();
        }
    }

    @Override
    protected void grabInputFocus() {
        this.in.grabFocus();
    }

    @Override
    protected boolean hasSelectedText() {
        return this.in.getBuffer().getHasSelection();
    }

    @Override
    protected int getCursorPosition() {
        return this.in.getBuffer().getCursorPosition();
    }

    @Override
    protected String getCurrentTextToCurser() {
        return this.in.getBuffer().getText(this.in.getBuffer().getIterStart(), this.in.getBuffer().getIter(this.in.getBuffer().getInsert()), true);
    }

    @Override
    protected String getCurrentTextFromCurser() {
        return this.in.getBuffer().getText(this.in.getBuffer().getIter(this.in.getBuffer().getInsert()), this.in.getBuffer().getIterEnd(), true);
    }

    @Override
    protected void placeCursorAt(int cursorPosition) {
        this.in.getBuffer().placeCursor(this.in.getBuffer().getIter(cursorPosition));
    }

    @Override
    protected void appendLine(String term, List<TuxCalculator.HighlightPart> highlightedTerm, TuxCalculator.Result result) {
        StringBuilder termBuilder = new StringBuilder();
        int off = this.out.getBuffer().getCharCount();
        if (off != 0) {
            termBuilder.append("\n");
            off += 1;
        }
        for (TuxCalculator.HighlightPart part : highlightedTerm) {
            TextTag tag = this.outputHighlightTags.getOrDefault(part.type(), null);
            if (tag != null) {
                this.textTags.add(new TextTagKey(off, off + (int) part.content().codePoints().count(), "", tag));
            }
            termBuilder.append(part.content());
            off += (int) part.content().codePoints().count();
        }
        
        this.out.getBuffer().setText(this.out.getBuffer().getText() + termBuilder);
        
        int resultStart = this.out.getBuffer().getCharCount();
        this.out.getBuffer().setText(this.out.getBuffer().getText() + "\n" + result);
        int resultEnd = this.out.getBuffer().getCharCount();
        
        if (result instanceof TuxCalculator.Error err) {
            String tooltip = null;
            if (!err.trace().isEmpty()) tooltip = String.join("\n", err.trace());
            this.textTags.add(new TextTagKey(resultStart, resultEnd, tooltip, this.outTagError));
        } else {
            this.textTags.add(new TextTagKey(resultStart, resultEnd, null, this.outTag));
        }
        
        this.out.getBuffer().removeAllTags(this.out.getBuffer().getIterStart(), this.out.getBuffer().getIterEnd());
        for (TextTagKey tag : this.textTags) {
            this.out.getBuffer().applyTag(tag.tag(), this.out.getBuffer().getIter(tag.start()), this.out.getBuffer().getIter(tag.end()));
        }

        this.scrollPane.getVAdjustment().setValue(this.scrollPane.getVAdjustment().getUpper());
    }

    private static boolean isDarkTheme() {
        boolean dark = false;
        String envTheme = System.getenv("GTK_THEME");
        if (envTheme != null) {
            dark = envTheme.toLowerCase(Locale.ROOT).contains("dark");
        } else try {
            Settings settings = Gtk.getSettings();
            Class<?> gObject = Class.forName("org.gnome.glib.Object");
            Method propBool = gObject.getDeclaredMethod("getPropertyBoolean", String.class);
            propBool.setAccessible(true);
            Method propString = gObject.getDeclaredMethod("getPropertyString", String.class);
            propString.setAccessible(true);
            String settingsTheme = (String) propString.invoke(settings, "gtk-theme-name");
            dark = settingsTheme.toLowerCase(Locale.ROOT).contains("dark");
            dark = dark || (boolean) propBool.invoke(settings, "gtk-application-prefer-dark-theme");
        } catch (Exception e) {
            //
        }
        return dark;
    }
    
    private Map<TuxCalculator.HighlightType, TextTag> createHighlightTags(TextTagTable table, boolean dark) {
        DesktopColors.ColorScheme scheme = dark ? DesktopColors.DARK_TERM : DesktopColors.LIGHT_TERM;

        Map<TuxCalculator.HighlightType, TextTag> map = new HashMap<>();
        for (TuxCalculator.HighlightType type : TuxCalculator.HighlightType.values()) {
            createTextTag(table, scheme, type).ifPresent(textTag -> map.put(type, textTag));
        }
        
        return Collections.unmodifiableMap(map);
    }

    private Optional<TextTag> createTextTag(TextTagTable table, DesktopColors.ColorScheme scheme, TuxCalculator.HighlightType type) {
        Optional<DesktopColors.Style> style = scheme.get(type);
        if (style.isPresent()) {
            TextTag tag = new TextTag(table);
            if (style.get().color().isPresent()) {
                tag.setForeground(String.format("#%06x", 0xFFFFFF & style.get().color().get().getRGB()));
            }
            if ((style.get().flags() & DesktopColors.Style.FLAG_BOLD) != 0) {
                tag.setWeight(Weight.BOLD);
            } else if ((style.get().flags() & DesktopColors.Style.FLAG_SEMIBOLD) != 0) {
                tag.setWeight(Weight.SEMIBOLD);
            }
            if ((style.get().flags() & DesktopColors.Style.FLAG_OBLIQUE) != 0) {
                tag.setStyle(Style.OBLIQUE);
            }
            if ((style.get().flags() & DesktopColors.Style.FLAG_UNDERLINE) != 0) {
                tag.setUnderline(Underline.SINGLE);
            }
            if ((style.get().flags() & DesktopColors.Style.FLAG_UNDERLINE) != 0) {
                tag.setUnderline(Underline.SINGLE);
            }
            if ((style.get().flags() & DesktopColors.Style.FLAG_STRIKETHROUGH) != 0) {
                tag.setStrikethrough(true);
            }
            return Optional.of(tag);
        } else {
            return Optional.empty();
        }
    }
    
    private record TextTagKey(int start, int end, @Nullable String tooltip, TextTag tag) {}
}
