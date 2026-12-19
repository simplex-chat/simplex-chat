import java.awt.datatransfer.DataFlavor;
import java.awt.datatransfer.Transferable;
import java.awt.dnd.DnDConstants;
import java.awt.dnd.DragSource;
import java.awt.dnd.DragSourceAdapter;
import java.awt.dnd.DragSourceDropEvent;
import java.io.File;
import java.util.List;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.SwingConstants;
import javax.swing.SwingUtilities;

public class DragFile {
  public static void main(String[] args) throws Exception {
    File file = new File(args[0]).getAbsoluteFile();
    Transferable files = new Transferable() {
      public DataFlavor[] getTransferDataFlavors() {
        return new DataFlavor[] {DataFlavor.javaFileListFlavor};
      }

      public boolean isDataFlavorSupported(DataFlavor flavor) {
        return DataFlavor.javaFileListFlavor.equals(flavor);
      }

      public Object getTransferData(DataFlavor flavor) {
        return List.of(file);
      }
    };
    SwingUtilities.invokeAndWait(() -> {
      JFrame frame = new JFrame("drag source");
      JLabel label = new JLabel(file.getName(), SwingConstants.CENTER);
      DragSource.getDefaultDragSource().createDefaultDragGestureRecognizer(label, DnDConstants.ACTION_COPY, gesture ->
        gesture.startDrag(DragSource.DefaultCopyDrop, files, new DragSourceAdapter() {
          @Override
          public void dragDropEnd(DragSourceDropEvent end) {
            System.out.println("drop accepted: " + end.getDropSuccess());
            System.exit(0);
          }
        }));
      frame.add(label);
      frame.setBounds(Integer.parseInt(args[1]), Integer.parseInt(args[2]), 240, 120);
      frame.setVisible(true);
    });
  }
}
