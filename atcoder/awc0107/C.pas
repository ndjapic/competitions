program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort #pointers #bisect
uses
	generics.collections,
	generics.defaults, math, SysUtils;
const
	NN = 100 * 1000;
var
	n, q, i, j, x, l, r, vl, vr: int32;
	Line: string;
	Tokens: TStringArray;
	s: array [1 .. NN] of string;
	v: array [1 .. NN] of int32;
	products: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function comp(constref l, r: int32): int32;
begin
	result := comparevalue(v[l], v[r]);
	if result = 0 then
		result := comparevalue(l, r);
end;

function BisectLeft(x: int32): int32;
var
	l, r, m: int32;
begin
	l := -1;
	r := n;
	while r-l > 1 do begin
		m := (r+l) div 2;
		if v[products[m]] < x then
			l := m
		else
			r := m;
	end;
	result := r;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, q);

	products := tlist<int32>.create;
	for i := 1 to n do begin
		Readln(Line);
		Tokens := Line.Split([' '], TStringSplitOptions.ExcludeEmpty);
		s[i] := Tokens[0];
		v[i] := StrToInt(Tokens[1]);
		products.add(i);
		products.exchange(i-1, random(i));
	end;
	products.sort(tcomparer<int32>.construct(comp));

	for j := 1 to q do begin
		readln(x);
		l := BisectLeft(x);

		if l = n then begin
			l := BisectLeft(v[products[l-1]]);
			r := l;
		end else if v[products[l]] = x then begin
			r := BisectLeft(x+1) - 1;
		end else if l = 0 then begin
			r := l;
		end else begin
			r := l;
			l := BisectLeft(v[products[l-1]]);
			vr := v[products[r]];
			vl := v[products[l]];

			if vr - x < x - vl then
				l := r
			else if vr - x > x - vl then
				r := l
			else if products[r] < products[l] then
				l := r
			else
				r := l;
		end;

		for i := l to r do begin
			write(s[products[i]]);
			if i < r then write(' ')
		end;
		writeln;
	end;

	products.free;
end.
