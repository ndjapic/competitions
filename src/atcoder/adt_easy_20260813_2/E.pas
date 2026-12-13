program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA
uses
	generics.collections, generics.defaults, math;
const
	NN = 300 * 1000;
var
	n, l, i, a, b, c, d: int32;
	s, ans: int64;
	t: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, l);

	t := tlist<int32>.create;
	s := 0;
	t.add(0);

	for i := 2 to n do begin
		read(d);
		inc(s, d);
		if s >= l then dec(s, l);
		t.add(s);
		t.exchange(i-1, random(i));
	end;
	readln;
	t.sort;

	ans := 0;
	if l mod 3 = 0 then begin
		l := l div 3;
		a := 0;
		b := 0;
		c := 0;
		while c < l do
			if t[b] - t[a] < l then
				inc(b)
			else if t[b] - t[a] > l then
				inc(a)
			else if t[c] - t[b] < l then
				inc(c)
			else if t[c] - t[b] > l then
				inc(b)
			else begin
				inc(ans);
				inc(a);
			end;
	end;

	writeln(ans);
	t.free;
end.
