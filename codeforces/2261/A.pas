program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, i, l, r: int8;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);

		l := 1;
		r := n;
		while s[l] = '0' do inc(l);
		while s[r] = '0' do dec(r);

		i := l+1;
		while (i < r) and (s[i] = '0') do inc(i);

		if l = r then
			writeln(0)
		else if i >= r then
			writeln(1)
		else
			writeln(r-l);

	end;
end.
