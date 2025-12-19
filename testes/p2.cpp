void main() {
	int n;
	int p;
	int saida;
	int x;
	int y;
	int soma;
	int i;
	cout << "digite a qtd de competidores:\n";
	cin >> n;
	if( (n >= 1) && (n <= 1000) ) {
		cout << "digite a qtd minima de pontuacao:\n";
		cin >> p;
		if( (p >= 1) && (p <= 1000) ) {
			i = 1;
			saida = 0;
			while( i <= n ) {
				cin >> x;
				if( (x >= 0) && (x <= 400) ) {
					cin >> y;
					if( (y >= 0) && (y <= 400) ) {
						soma = x + y;
						if( soma >= p ) {
							saida = saida + 1;
						}
						else {}
						i = i + 1;
					}
					else {
						cout << "pontuacao da segunda fase do competidor "
							 << i << " fora do limite\n";
						i = n + 1;
					}
				}
				else {
					cout << "pontuacao da primeira fase do competidor "
						 << i << " fora do limite\n";
					i = n + 1;
				}
			}
			cout << "Saida: " << saida << "\n";
		}
		else {
			cout << "Qtd minima de pontuacao invalida\n";
		}
	}
	else {
		cout << "numero de competidores invalido\n";
	}
}
