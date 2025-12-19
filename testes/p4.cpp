bool divisivel(int a, int b){
	float d;
	d = a / b;
	int k;
	k = teto(d);
	return (k == d);
}

int resto(int x, int y){
	int result;
	float divisao;
	int pisoDivisao;
	int parteInteira;
	if (x < y){
		result = x;
	}
	else{	
		divisao = x / y; // 3.8
		pisoDivisao = piso(divisao);
		parteInteira = pisoDivisao * y;
		result = x - parteInteira;
	}
	return result;
}

int piso(float z){
	int k;
	int res;
	k = teto(z);
	if (k == z) {
		res = k;
	} 
	else {
		res = k-1;
	}
	return res;
}

int teto (float w){
	int i;
	int res;
	i = 1;
	while (i < w){
		i = i + 1;
	}
	return i;
}

int mdc (int n, int m){
	int resultado;
	int restoMN;
	int mdcNR;
	if (divisivel(n, m)){
		resultado = m;
	}
	else{
		if (divisivel(m, n)){
			resultado = n;
		}
		else{
			if ( m > n){
				restoMN = resto(m, n);
				mdcNR = mdc(n, restoMN);
				resultado = mdcNR;
			}
			else{
				if ( n > m){
					restoMN = resto(n, m);
					mdcNR = mdc(m, restoMN);
					resultado = mdcNR;
				}
				else{
				}
			}
		}
	}
	return resultado;
}


void main (){
	int resultMDC;
	int n;
	int m;
	cin >> n;
	if (n != n) {} else {
	cin >> m;
	if (m != m) {} else {
	resultMDC = mdc(n, m);
	cout << "Resultado do MDC (" << n << ", " << m << ") = " << resultMDC << "\n"; }}
}
