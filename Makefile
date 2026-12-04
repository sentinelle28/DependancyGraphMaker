CC = ocamlc
CFLAGS = -w +A -I build
BUILD_DIR = build
MAIN = dependacy_graph_maker
QS = $(BUILD_DIR)/quick_search.cmo $(BUILD_DIR)/file_explorer.cmo
TARGET = $(BUILD_DIR)/dgm

.RECIPEPREFIX = >
clearterminal:
>clear

build_caml: clearterminal $(TARGET)
$(TARGET): $(QS)
>$(CC) $(CFLAGS) $(MAIN).ml -i > $(MAIN).mli
>$(CC) $(CFLAGS) $(MAIN).mli -c 
>$(CC) $(CFLAGS) $(MAIN).ml -o  build/dgm
>mv *.cmi build/
>mv *.cmo build/


$(BUILD_DIR)/%.cmo: %.ml
>$(CC) $(CFLAGS) $^ -i > $(patsubst %.ml,%.mli,$^)
>$(CC) $(CFLAGS) $(patsubst %.ml,%.mli,$^) -c 
>$(CC) $(CFLAGS) $^ -c
>mv *.cmo $(BUILD_DIR)
>mv *.cmi $(BUILD_DIR)
