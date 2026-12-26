package org.kissweb;

import org.junit.jupiter.api.Test;

import javax.imageio.ImageIO;
import java.awt.Color;
import java.awt.Graphics2D;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;

import static org.junit.jupiter.api.Assertions.*;

class ImageTest {

    private static byte[] encode(BufferedImage image, String type) throws IOException {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        assertTrue(ImageIO.write(image, type, out));
        return out.toByteArray();
    }

    private static BufferedImage resize(BufferedImage image, String type, int size) throws IOException {
        return ImageIO.read(new ByteArrayInputStream(Image.resizeImage(encode(image, type), type, size)));
    }

    /** A blue square in the middle of a transparent image. */
    private static BufferedImage transparent() {
        BufferedImage image = new BufferedImage(400, 200, BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = image.createGraphics();
        g.setColor(Color.BLUE);
        g.fillRect(150, 50, 100, 100);
        g.dispose();
        return image;
    }

    /** One-pixel vertical black lines, every fourth pixel, on white: 25% black everywhere. */
    private static BufferedImage lines() {
        BufferedImage image = new BufferedImage(400, 200, BufferedImage.TYPE_INT_RGB);
        for (int x = 0; x < 400; x++)
            for (int y = 0; y < 200; y++)
                image.setRGB(x, y, x % 4 == 0 ? 0x000000 : 0xFFFFFF);
        return image;
    }

    @Test
    void resizeKeepsTransparency() throws IOException {
        for (String type : new String[]{"png", "gif"}) {
            BufferedImage out = resize(transparent(), type, 100);
            assertEquals(100, out.getWidth(), type);
            assertEquals(50, out.getHeight(), type);
            assertEquals(0, out.getRGB(2, 2) >>> 24, type + " background");
            assertEquals(0xFF0000FF, out.getRGB(50, 25), type + " foreground");
        }
    }

    @Test
    void resizeAveragesRatherThanDropsPixels() throws IOException {
        for (String type : new String[]{"png", "bmp", "jpg"}) {
            BufferedImage out = resize(lines(), type, 100);
            for (int x = 10; x < 90; x++)
                assertEquals(191, out.getRGB(x, 25) & 0xFF, 6, type + " at " + x);
        }
    }

    @Test
    void smallOrUnreadableImagesAreUnchanged() throws IOException {
        byte[] small = encode(lines(), "png");
        assertSame(small, Image.resizeImage(small, "png", 400));
        byte[] junk = "not an image".getBytes();
        assertSame(junk, Image.resizeImage(junk, "png", 10));
        assertSame(small, Image.resizeImage(small, "webp", 10));
    }
}
