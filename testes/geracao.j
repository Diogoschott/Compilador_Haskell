.class public geracao
.super java/lang/Object

.field private static sc Ljava/util/Scanner;

.method public <init>()V
	aload_0
	invokenonvirtual java/lang/Object/<init>()V
	return
.end method

.method static <clinit>()V
	.limit stack 3
	new java/util/Scanner
	dup
	getstatic java/lang/System/in Ljava/io/InputStream;
	invokespecial java/util/Scanner/<init>(Ljava/io/InputStream;)V
	putstatic geracao/sc Ljava/util/Scanner;
	return
.end method

.method public static fat(I)I
	.limit stack 100
	.limit locals 1

	iload 0
	iconst_1
	if_icmple l0
	goto l1
l0:
	iconst_1
	ireturn
	goto l2
l1:
l2:
	iload 0
	iload 0
	iconst_1
	isub
	invokestatic geracao/fat(I)I
	imul
	ireturn
	iconst_0
	ireturn
.end method

.method public static media(ID)D
	.limit stack 100
	.limit locals 5

	iload 0
	i2d
	dload 1
	dadd
	iconst_2
	i2d
	ddiv
	dstore 3
	dload 3
	dreturn
	dconst_0
	dreturn
.end method

.method public static mostra(Ljava/lang/String;)V
	.limit stack 100
	.limit locals 1

	getstatic java/lang/System/out Ljava/io/PrintStream;
	aload 0
	invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V
	return
.end method

.method public static dobro(I)I
	.limit stack 100
	.limit locals 1

	iload 0
	iconst_2
	imul
	ireturn
	iconst_0
	ireturn
.end method

.method public static main([Ljava/lang/String;)V
	.limit stack 100
	.limit locals 8

	getstatic java/lang/System/out Ljava/io/PrintStream;
	ldc "fatorial de 5:"
	invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V
	getstatic java/lang/System/out Ljava/io/PrintStream;
	iconst_5
	invokestatic geracao/fat(I)I
	invokevirtual java/io/PrintStream/println(I)V
	iconst_3
	ldc2_w 4.5
	invokestatic geracao/media(ID)D
	dstore 4
	getstatic java/lang/System/out Ljava/io/PrintStream;
	dload 4
	invokevirtual java/io/PrintStream/println(D)V
	iconst_0
	istore 1
	iconst_0
	istore 3
l3:
	iload 1
	bipush 10
	if_icmplt l6
	goto l5
l6:
	iload 1
	bipush 7
	if_icmpeq l5
	goto l4
l4:
	iload 3
	iload 1
	iadd
	istore 3
	iload 1
	iconst_1
	iadd
	istore 1
	goto l3
l5:
	getstatic java/lang/System/out Ljava/io/PrintStream;
	iload 3
	invokevirtual java/io/PrintStream/println(I)V
	iload 1
	bipush 7
	if_icmpeq l7
	goto l10
l10:
	iload 1
	bipush 100
	if_icmpgt l7
	goto l8
l7:
	getstatic java/lang/System/out Ljava/io/PrintStream;
	ldc "parou no 7"
	invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V
	goto l9
l8:
	getstatic java/lang/System/out Ljava/io/PrintStream;
	ldc "erro"
	invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V
l9:
	ldc "abc"
	astore 6
	ldc "abd"
	astore 7
	aload 6
	aload 7
	invokevirtual java/lang/String/compareTo(Ljava/lang/String;)I
	iflt l11
	goto l12
l11:
	ldc "abc < abd"
	invokestatic geracao/mostra(Ljava/lang/String;)V
	goto l13
l12:
l13:
	aload 6
	aload 7
	invokevirtual java/lang/String/compareTo(Ljava/lang/String;)I
	ifne l14
	goto l15
l14:
	ldc "diferentes"
	invokestatic geracao/mostra(Ljava/lang/String;)V
	goto l16
l15:
l16:
	iconst_3
	ineg
	sipush 200
	iadd
	ldc 40000
	iadd
	istore 2
	getstatic java/lang/System/out Ljava/io/PrintStream;
	iload 2
	invokevirtual java/io/PrintStream/println(I)V
	iconst_5
	invokestatic geracao/dobro(I)I
	pop
	ldc2_w 0.01
	bipush 100
	i2d
	dmul
	dstore 4
	getstatic java/lang/System/out Ljava/io/PrintStream;
	dload 4
	invokevirtual java/io/PrintStream/println(D)V
	dload 4
	d2i
	istore 1
	getstatic java/lang/System/out Ljava/io/PrintStream;
	iload 1
	invokevirtual java/io/PrintStream/println(I)V
	getstatic geracao/sc Ljava/util/Scanner;
	invokevirtual java/util/Scanner/nextInt()I
	istore 2
	getstatic geracao/sc Ljava/util/Scanner;
	invokevirtual java/util/Scanner/nextDouble()D
	dstore 4
	getstatic geracao/sc Ljava/util/Scanner;
	invokevirtual java/util/Scanner/next()Ljava/lang/String;
	astore 6
	getstatic java/lang/System/out Ljava/io/PrintStream;
	iload 2
	iconst_1
	iadd
	invokevirtual java/io/PrintStream/println(I)V
	getstatic java/lang/System/out Ljava/io/PrintStream;
	dload 4
	iconst_2
	i2d
	dmul
	invokevirtual java/io/PrintStream/println(D)V
	getstatic java/lang/System/out Ljava/io/PrintStream;
	aload 6
	invokevirtual java/io/PrintStream/println(Ljava/lang/String;)V
	return
.end method
