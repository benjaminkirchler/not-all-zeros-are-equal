# Overleaf: build with XeLaTeX (the fonts and unicode text are set up for it; pdfLaTeX also works).
$pdf_mode = 5;
$xelatex = 'xelatex -interaction=nonstopmode -file-line-error %O %S';
