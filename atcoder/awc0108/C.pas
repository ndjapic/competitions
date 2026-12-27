program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #prefix #sufix #average
uses
	math;
const
	NN = 1000 * 1000 + 1;
var
	n, k, i: int32;
	mx, ans: int64;
	f: array [1 .. NN] of int32;
	s: array [0 .. NN] of int64;
	pre, suf: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	s[0] := 0;
	pre[0] := -(1 shl 30);
	suf[n+1] := pre[0];

	for i := 1 to n do begin
		read(f[i]);
		s[i] := s[i-1] + f[i];
		pre[i] := max(pre[i-1], f[i]);
	end;
	readln;

	for i := n downto 1 do suf[i] := max(suf[i+1], f[i]);

	ans := high(int64);
	for i := k to n do begin
		mx := s[i] - s[i-k];
		if i > k then
			mx := max(mx, pre[i-k] * k);
		if i < n then
			mx := max(mx, suf[i+1] * k);
		ans := min(ans, mx);
	end;

	writeln(ans / k :0:6);
end.
