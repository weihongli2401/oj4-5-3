#include<cstdio>
#include<cstring>
struct eclipse{
	int ag;
	int bg;
	int p;
};
eclipse G;

struct point{
	int x;
	int y;
	int z = 1; 
};

int mul(int a, int b, int mod){
  	return a * 1ll * b % mod;
}
int add(int a, int b, int mod){
  	return (a += b) >= mod ? (a - mod) : a;
}
int powe(int base, int n, int mod) {
  	int ans = 1;
  	for (int k = n; k; k >>= 1, base = mul(base, base, mod)){
  		if (k & 1) ans = mul(ans, base, mod);
  	}	    
  	return ans;
}
int inv(int base, int mod){
	return powe(base, mod-2, mod);
} 

point addG(point a, point b){
	point c;
	if(a.z==0){
		c.x=b.x;
		c.y=b.y;
		c.z=1;
		return c;
	}else if(b.z==0){
		c.x=a.x;
		c.y=a.y;
		c.z=1;
		return c;
	}
	if(a.x==b.x){
		if(a.y==b.y){
			int s1 = (3*(a.x*1ll*a.x)%G.p+G.ag)%G.p;
			int s = mul(s1, inv((2*a.y)%G.p, G.p), G.p);
			c.x = add(mul(s,s, G.p),G.p-mul(2,a.x, G.p), G.p);
			c.y = add(mul(s, add(a.x, G.p - c.x, G.p), G.p), (G.p-a.y), G.p);
			c.z = 1;
			return c;
		}else{
			c.z=0;
			c.x=0;
			c.y=0;
			return c;
		}
	}else{
		int s = mul(add(b.y, G.p-a.y, G.p), inv(add(b.x, G.p-a.x, G.p), G.p), G.p);
		c.x = add(mul(s,s, G.p), G.p-add(a.x, b.x, G.p), G.p);
		c.y = add(mul(s, add(a.x, G.p - c.x, G.p), G.p), (G.p-a.y),G.p);
		c.z = 1;
		return c;
	}
}
point mulG(point base, int n){
	//printf("G.p=%d, base.x=%d, base.y=%d\n", G.p, base.x, base.y);
	point ans;
	ans.z=0; ans.x=1;ans.y=1;
  	for (int k = n; k; k >>= 1, base = addG(base, base)){
  		if (k & 1) ans = addG(ans, base);
  	}	    
  	return ans;
}

int IP(int m) {
    int res = 0;
    res |= ((m>>1)&1);
    res |= ((m>>5)&1) << 1;
    res |= ((m>>2)&1) << 2;
    res |= ((m>>0)&1) << 3;
    res |= ((m>>3)&1) << 4;
    res |= ((m>>7)&1) << 5;
    res |= ((m>>4)&1) << 6;
    res |= ((m>>6)&1) << 7;
    return res;
}
int IP_inv(int n) {
    int res = 0;
    res |= ((n>>3)&1) << 0;
    res |= ((n>>0)&1) << 1;
    res |= ((n>>2)&1) << 2;
    res |= ((n>>4)&1) << 3;
    res |= ((n>>6)&1) << 4;
    res |= ((n>>1)&1) << 5;
    res |= ((n>>7)&1) << 6;
    res |= ((n>>5)&1) << 7;
    return res;
}
int Theta(int n){
	return ((n>>4)&0xf) | (n&0xf)<<4;
} 
int Prod(int n, int k){
	int s0[4][4] = {
		{1, 0, 3, 2},
		{3, 2, 1, 0},
		{0, 2, 1, 3},
		{3, 1, 3, 2}
	};
	int s1[4][4] = {
		{0, 1, 2, 3},
		{2, 0, 1, 3},
		{3, 0, 1, 0},
		{2, 1, 0, 3}
	};
	int p[8];
	p[0] = ((n>>7)&1) ^ (k&1);
	p[1] = ((n>>4)&1) ^ ((k>>1) & 1);
	p[2] = ((n>>5)&1) ^ ((k>>2) & 1);
	p[3] = ((n>>6)&1) ^ ((k>>3) & 1);
	p[4] = ((n>>5)&1) ^ ((k>>4) & 1);
	p[5] = ((n>>6)&1) ^ ((k>>5) & 1);
	p[6] = ((n>>7)&1) ^ ((k>>6) & 1);
	p[7] = ((n>>4)&1) ^ ((k>>7) & 1);
	
	int q[4];
	q[0] = s0[2*p[0]+p[3]][2*p[1]+p[2]]/2;
	q[1] = s0[2*p[0]+p[3]][2*p[1]+p[2]]%2;
	q[2] = s1[2*p[4]+p[7]][2*p[5]+p[6]]/2;
	q[3] = s1[2*p[4]+p[7]][2*p[5]+p[6]]%2;
	
	int ret=0;
	ret |= (n&1) ^ q[1];
	ret |= (((n>>1)&1) ^ q[3]) << 1;
	int qi = q[1] | (q[3]<<1) | (q[2]<<2) | (q[0]<<3);
	return n ^ qi;
}
void Genk(int k, int& k1, int& k2){
	int p10[10] = {2,4,1,6,3,9,0,8,7,5};
	int p8[8] = {5,2,6,3,7,4,9,8};
	int s=0;
	for(int i=0;i<10;i++){
		s |= ((k>>p10[i]) & 1) << i;
	}
	int t = ((s>>1) & 0xf) | ((s&0x1)<<4) | (((s>>6) & 0xf) << 5) | ((s & 0x20) << 4);
	int u = ((t>>2) & 0x7) | ((t&0x3)<<3) | (((t>>7) & 0x7) << 5) | ((t & 0x60) << 3);
	k1 = 0;
	k2 = 0;
	for(int i=0;i<8;i++){
		k1 |= ((t>>p8[i]) & 1) << i;
		k2 |= ((u>>p8[i]) & 1) << i;
	}
	//printf("k:%d,s:%d,t:%d,u:%d, k1:%d, k2:%d\n",k,s,t,u,k1,k2);
	return;
}

int Encode(int n, int k){
	int k1, k2;
	Genk(k, k1, k2);
	return IP_inv(Prod(Theta(Prod(IP(n), k1)), k2));
}
int Decode(int n, int k){
	int k1, k2;
	Genk(k, k1, k2);
	return IP_inv(Prod(Theta(Prod(IP(n), k2)), k1));
}

int numch(char c){
	if(c>='0'&&c<='9'){
		return c-'0';
	}
	if(c>='a'&&c<='f'){
		return c-'a'+10;
	}
}
char chnum(int n){
	if(n>=0&&n<=9){
		return n+'0';
	}
	if(n>=10&&n<=15){
		return (n-10)+'A';
	}
}
char strm[1000000];
char putcode[1000000];
char retmes[1000];

int main(){
	int ag,bg,p,xg,yg;
	point g; g.z=1;
	scanf("%d %d %d %d %d", &(G.ag),&(G.bg),&(G.p),&(g.x),&(g.y));
	int a,b,be;
	
	printf("gen\n");
	fflush(stdout);
	scanf("%d",&b);
	point B = mulG(g, b);
	
	printf("pub_s{%d} {%d}\n", B.x, B.y);
	fflush(stdout);
	
	printf("gen\n");
	fflush(stdout);
	scanf("%d",&be);
	point Be = mulG(g, be);
	
	printf("pub_e{%d} {%d}\n", Be.x, Be.y);
	fflush(stdout);
	
	point A,Ae;
	printf("req_s\n");fflush(stdout);
	scanf("%d %d" , &(A.x), &(A.y));
	
	printf("req_e\n");fflush(stdout);
	scanf("%d %d" , &(Ae.x), &(Ae.y));
	
	printf("req_m\n");fflush(stdout);
	scanf("%s", strm);
	
	point Kx = mulG(Ae,b);
	int K = (Kx.x ^ Kx.y) & 0x3ff;
	
	
	int lenm = strlen(strm);
	int cnt=0;
	int cnts[26];
	int lets[26];
	for(int i=0;i<26;i++){
		cnts[i] = 0;
		lets[i] = 0;
	}
	
	for(int i=0;2*i<lenm;i++){
		int ch1 = 16 * numch(strm[2*i]) + numch(strm[2*i+1]);
		int ch =  Decode(ch1, 436);
		//printf("%d,%d;\n",ch1, ch);
		if(ch>='a'&&ch<='z'){
			ch -= 0x20; 
		}
		if(ch>='A'&&ch<='Z'){
			int j;
			for(j=0;j<cnt;j++){
				if(lets[j]==ch){
					cnts[j]++;
					break;
				}
			}
			if(j==cnt){
				lets[cnt] = ch;
				cnts[cnt] = 1;
				cnt++;
			}
		}
	}
	/*
	for(int i=0;i<cnt;i++){
		printf("%c:%d;", char(lets[i]), cnts[i]);
	}*/
	retmes[0] = '{';
	int l = 1;
	int digits[10];
	int digitlen;
	for(int i=0;i<cnt;i++){
		retmes[l] = lets[i];
		retmes[l+1] = ':';
		int kk = cnts[i];
		digitlen = 0;
		while(kk>0){
			digits[digitlen] = kk%10;
			kk = kk/10;
			digitlen++;
		}
		for(int j=2;j<=digitlen+1;j++){
			retmes[l+j] = digits[digitlen - j + 1] + '0';
		}
		retmes[l+digitlen+2] = ',';
		l = l + digitlen + 3;
	}
	if(l>1){
		retmes[l-1] = '}';
	}else{
		retmes[l] = '}';
		l++; 
	}
	//printf("\nl:%d,%s\n",l,retmes);
	Kx = mul(A,be);
	K = (Kx.x ^ Kx.y) & 0x3ff;
	for(int i=0;i<l;i++){
		int w = Encode(int(retmes[i]), K);
		int w1 = w/16;
		int w2 = w%16;
		putcode[2*i]=chnum(w1);
		putcode[2*i+1]=chnum(w2);
	}
	printf("%s\n", putcode);fflush(stdout);
	
}
