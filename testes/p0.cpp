int calcula (int a, int b) {
	int c;
	c = a + b;
	return c;
}

void main() {
	int x;
	int y;
	int z;
	x=2;
	y=3;
	z = calcula(x , y);
	cout << "Valor da soma : " << z;
}
