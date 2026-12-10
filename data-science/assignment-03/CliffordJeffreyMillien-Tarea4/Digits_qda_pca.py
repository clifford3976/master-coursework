from tkinter import *
import numpy as np
import matplotlib.pyplot as plt
import cv2
from IPython.display import clear_output
import pyscreenshot as ImageGrab


class DigitsQDAPCA(Frame):
    """Applet para dibujar un dígito y clasificarlo con PCA + QDA."""

    def __init__(self, parent, img_width, img_height, pca, x_pca, y_train, clas_model):
        Frame.__init__(self, parent)
        self.parent = parent
        self.color = "black"
        self.brush_size = 12
        self.img_width = img_width
        self.img_height = img_height
        self.pca = pca
        self.x_pca = x_pca
        self.y_train = y_train
        self.model = clas_model
        self.pred_label = None
        self.setUI()

    def set_brush_size(self, new_size):
        self.brush_size = new_size

    def draw(self, event):
        self.canv.create_oval(
            event.x - self.brush_size, event.y - self.brush_size,
            event.x + self.brush_size, event.y + self.brush_size,
            fill=self.color, outline=self.color
        )

    def save(self):
        """Captura el canvas como imagen PNG sin usar Ghostscript."""
        self.canv.update()

        x = self.canv.winfo_rootx()
        y = self.canv.winfo_rooty()
        x1 = x + self.canv.winfo_width()
        y1 = y + self.canv.winfo_height()

        img = ImageGrab.grab(bbox=(x, y, x1, y1))
        img.save("result.png")

        x_proj, pred = self.project()
        # Si quieres mostrar la proyección, descomenta esta línea:
        # self.show_proj(x_proj)
        self.show_digit(pred)

    def project(self):
        """Procesa la imagen dibujada y devuelve proyección PCA + predicción."""
        im = cv2.imread("result.png", 0)
        im = cv2.resize(im, (28, 28))
        im = cv2.bitwise_not(im)
        im = im.astype(np.float64)

        # Aplanar a vector de 784
        x = im.reshape(1, self.img_width * self.img_height)

        # Aplicar PCA
        x_pca_digit = self.pca.transform(x)

        # Predecir con QDA
        pred = self.model.predict(x_pca_digit)[0]

        return x_pca_digit, int(pred)

    def show_proj(self, x):
        clear_output(wait=False)
        plt.figure(figsize=(10, 8))
        plt.scatter(
            self.x_pca[:, 0], self.x_pca[:, 1],
            c=self.y_train, edgecolor='none', alpha=0.5,
            cmap=plt.cm.get_cmap('rainbow', 10)
        )
        plt.xlabel('Componente principal 1')
        plt.ylabel('Componente principal 2')
        plt.colorbar()
        plt.scatter(x[:, 0], x[:, 1], c='black', s=80)
        plt.show()

    def show_digit(self, digit):
        if self.pred_label is not None:
            self.pred_label.destroy()

        self.pred_label = Label(self, text=f"Predicción: {digit}", font=("Arial", 12))
        self.pred_label.grid(row=1, column=4, padx=5, pady=5)

    def clear_canvas(self):
        self.canv.delete("all")
        if self.pred_label is not None:
            self.pred_label.destroy()
            self.pred_label = None

    def setUI(self):
        self.parent.title("Clasificación de dígitos con PCA + QDA")
        self.pack(fill=BOTH, expand=1)
        self.columnconfigure(6, weight=1)
        self.rowconfigure(2, weight=1)

        self.canv = Canvas(self, bg="white", width=280, height=280)
        self.canv.grid(row=2, column=0, columnspan=7, padx=5, pady=5, sticky=E + W + S + N)
        self.canv.bind("<B1-Motion>", self.draw)

        size_lab = Label(self, text="Brush size:")
        size_lab.grid(row=0, column=0, padx=5)

        btn1 = Button(self, text="7", width=10, command=lambda: self.set_brush_size(7))
        btn1.grid(row=0, column=2)

        btn2 = Button(self, text="10", width=10, command=lambda: self.set_brush_size(10))
        btn2.grid(row=0, column=3)

        btn3 = Button(self, text="20", width=10, command=lambda: self.set_brush_size(20))
        btn3.grid(row=0, column=4)

        done_lab = Label(self, text="Ejecutar")
        done_lab.grid(row=1, column=0, padx=5)

        done_btn = Button(self, text="Clasificar", width=10, command=self.save)
        done_btn.grid(row=1, column=2)

        clear_btn = Button(self, text="Borrar", width=10, command=self.clear_canvas)
        clear_btn.grid(row=1, column=3, sticky=W)