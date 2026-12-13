program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, m: int8;
	ch: char;
	p, q: string;
	c: array ['a' .. 'z'] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, m);
		readln(p);
		readln(q);

		for ch := 'a' to 'z' do c[ch] := 0;

		for ch in p do inc(c[ch]);
		for ch in q do dec(c[ch]);

		dec(c['s']);
		dec(c['i']);
		dec(c['x']);

		ch := 'a';
		while (ch <= 'z') and (c[ch] = 0) do inc(ch);

		if ch > 'z' then
			writeln('YES')
		else
			writeln('NO');

	end;
end.
